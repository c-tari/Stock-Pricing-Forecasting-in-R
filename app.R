pkgs <- c("shiny", "timeDate", "bslib", "tidyverse", "tidyquant", "lubridate", "forecast", "scales", "glue", "patchwork", "purrr")
new_pkgs <- pkgs[!(pkgs %in% installed.packages()[,"Package"])]
if(length(new_pkgs)) install.packages(new_pkgs)

# app.R — Pinterest Board + Click-to-Expand Focus View + Portfolio Compare
# Candles + BBands + RSI + US-Trading-Day Forecasts + Mini Panels + Summary Table
# ------------------------------------------------------------------------------

library(shiny)
library(bslib)
library(tidyverse)
library(tidyquant)
library(lubridate)
library(forecast)
library(scales)
library(glue)
library(patchwork)
library(timeDate)
library(purrr)

# ========== Small utilities ==========
function(a, b) if (!is.null(a)) a else b

# ======================= Data & Modeling Helpers ============================

pull_prices <- function(ticker, lookback_days = 730) {
  from <- Sys.Date() - lookback_days
  tq_get(ticker, from = from, to = Sys.Date(), get = "stock.prices") %>%
    select(date, open, high, low, close, volume, adjusted) %>%
    arrange(date) %>%
    distinct(date, .keep_all = TRUE) %>%
    drop_na(close)
}

# NYSE holiday & trading days (US)
is_us_holiday <- function(dates) {
  yrs <- unique(lubridate::year(dates))
  nyse_holidays <- do.call(c, lapply(yrs, timeDate::holidayNYSE))
  as.Date(dates) %in% as.Date(nyse_holidays)
}

next_us_trading_days <- function(last_date, h) {
  out <- as.Date(character())
  d <- as.Date(last_date)
  while (length(out) < h) {
    d <- d + 1
    if (!(lubridate::wday(d) %in% c(1,7)) && !is_us_holiday(d)) {
      out <- c(out, d)
    }
  }
  out
}

fit_and_forecast <- function(price_vec, h) {
  fit <- auto.arima(price_vec, stepwise = TRUE, approximation = TRUE, seasonal = FALSE)
  fc  <- forecast(fit, h = h, level = 80) # tighter PI
  list(fit = fit, fc = fc)
}

# FIX: forecast dates follow US trading sessions (no broken lines)
prep_fc_tbl <- function(last_date, fc_obj) {
  h <- length(fc_obj$mean)
  if (is.null(h) || h == 0) {
    return(tibble(date = as.Date(character()), mean = numeric(), lower = numeric(), upper = numeric()))
  }
  future_dates <- next_us_trading_days(as.Date(last_date), h)
  tibble(
    date  = future_dates,
    mean  = as.numeric(fc_obj$mean),
    lower = as.numeric(fc_obj$lower[, 1]),
    upper = as.numeric(fc_obj$upper[, 1])
  )
}

calc_quick_stats <- function(df) {
  if (is.null(df) || !nrow(df)) {
    return(list(last_price = NA_real_, daily_change = NA_real_, ann_vol = NA_real_))
  }
  last_px <- tail(df$adjusted, 1)
  prev_px <- if (nrow(df) >= 2) df$adjusted[nrow(df) - 1] else NA_real_
  daily_ret <- if (is.na(prev_px)) NA_real_ else (last_px / prev_px - 1)
  
  vol <- tryCatch({
    df |>
      mutate(ret = adjusted / dplyr::lag(adjusted) - 1) |>
      slice_tail(n = 252) |>
      summarise(sigma = sd(ret, na.rm = TRUE) * sqrt(252)) |>
      dplyr::pull(sigma)
  }, error = function(e) NA_real_)
  
  list(last_price = last_px, daily_change = daily_ret, ann_vol = vol)
}

compute_indicators <- function(df_view, bb_n, bb_sd, rsi_n) {
  bb <- df_view %>%
    tq_mutate(
      select = c(high, low, close),
      mutate_fun = BBands,
      n = bb_n, sd = bb_sd, maType = "SMA",
      col_rename = c("bb_dn","bb_mavg","bb_up","bb_pctB")
    )
  rsi <- df_view %>%
    tq_mutate(
      select = adjusted,
      mutate_fun = RSI,
      n = rsi_n,
      col_rename = "rsi"
    )
  list(bb = bb, rsi = rsi)
}

# ======================= Plot Helpers =======================================

make_main_plot <- function(df_view, fc_tbl, chart_type, ticker, horizon_label, show_bb, bb_tbl) {
  base <- ggplot(df_view, aes(x = date)) +
    labs(
      title = glue("{ticker} · {horizon_label} View & Forecast"),
      subtitle = "Candles (OHLC) · Forecast on adjusted close · Optional Bollinger Bands",
      x = NULL, y = NULL
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      plot.margin = margin(5,10,5,10)
    ) +
    scale_x_date(date_labels = "%b %Y") +
    scale_y_continuous(labels = label_dollar())
  
  p <- if (identical(chart_type, "Candlesticks")) {
    base + tidyquant::geom_candlestick(
      aes(open = open, high = high, low = low, close = close),
      linewidth = 0.45
    )
  } else {
    base + geom_line(aes(y = adjusted), linewidth = 0.9)
  }
  
  # Safer BB overlay (filter NAs)
  if (show_bb && !is.null(bb_tbl) && nrow(bb_tbl)) {
    bb_ok <- dplyr::filter(bb_tbl, !is.na(bb_mavg), !is.na(bb_up), !is.na(bb_dn))
    if (nrow(bb_ok) > 1) {
      p <- p +
        geom_line(data = bb_ok, aes(y = bb_mavg), linewidth = 0.7, alpha = 0.95) +
        geom_line(data = bb_ok, aes(y = bb_up),   linewidth = 0.55, alpha = 0.75) +
        geom_line(data = bb_ok, aes(y = bb_dn),   linewidth = 0.55, alpha = 0.75)
    }
  }
  
  if (nrow(fc_tbl)) {
    p <- p +
      geom_ribbon(
        data = fc_tbl, aes(x = date, ymin = lower, ymax = upper),
        inherit.aes = FALSE, alpha = 0.18
      ) +
      geom_line(
        data = fc_tbl, aes(x = date, y = mean),
        inherit.aes = FALSE, linetype = "dashed", linewidth = 0.8
      )
  }
  p
}

# RSI panel (now included & defensive)
make_rsi_plot <- function(rsi_tbl) {
  rsi_ok <- rsi_tbl %>% dplyr::filter(!is.na(rsi))
  if (is.null(rsi_ok) || nrow(rsi_ok) < 2) {
    return(ggplot() + theme_void() + labs(title = "RSI", subtitle = "Insufficient data for RSI panel"))
  }
  ggplot(rsi_ok, aes(x = date, y = rsi)) +
    geom_line(linewidth = 0.8, na.rm = TRUE) +
    geom_hline(yintercept = 70, linetype = "dashed") +
    geom_hline(yintercept = 30, linetype = "dashed") +
    coord_cartesian(ylim = c(0, 100)) +
    labs(x = NULL, y = "RSI (0–100)") +
    theme_minimal(base_size = 11) +
    theme(
      panel.grid.minor = element_blank(),
      plot.margin = margin(t = 0, r = 10, b = 10, l = 10)
    ) +
    scale_x_date(date_labels = "%b %Y", guide = guide_axis(check.overlap = TRUE))
}

# Compact line + forecast (for mini panels)
make_mini_plot <- function(df, fc_tbl, title, lookback_days = 90) {
  if (is.null(df) || !nrow(df)) return(ggplot() + theme_void() + labs(title = title))
  df_view <- df |> filter(date >= (max(df$date) - lookback_days))
  if (!nrow(df_view)) return(ggplot() + theme_void() + labs(title = title))
  
  p <- ggplot(df_view, aes(x = date, y = adjusted)) +
    geom_line(linewidth = 0.8) +
    labs(title = title, x = NULL, y = NULL) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold"),
      panel.grid.minor = element_blank(),
      plot.margin = margin(5,10,5,10)
    ) +
    scale_x_date(date_labels = "%b %d") +
    scale_y_continuous(labels = label_dollar())
  
  if (nrow(fc_tbl)) {
    p <- p +
      geom_ribbon(data = fc_tbl, aes(x = date, ymin = lower, ymax = upper),
                  inherit.aes = FALSE, alpha = 0.18) +
      geom_line(data = fc_tbl, aes(x = date, y = mean),
                inherit.aes = FALSE, linetype = "dashed", linewidth = 0.8)
  }
  p
}

summarise_forecast <- function(fc_obj, horizon_label) {
  if (length(fc_obj$mean) == 0) {
    return(tibble(Horizon = horizon_label, Mean_Price = NA_real_, Lower_80 = NA_real_, Upper_80 = NA_real_))
  }
  tibble(
    Horizon    = horizon_label,
    Mean_Price = as.numeric(fc_obj$mean[length(fc_obj$mean)]),
    Lower_80   = as.numeric(fc_obj$lower[length(fc_obj$mean), 1]),
    Upper_80   = as.numeric(fc_obj$upper[length(fc_obj$mean), 1])
  )
}

# ======================= Portfolio Helpers ==================================

safe_pull_one <- function(ticker, months_back = 6) {
  tryCatch({
    pull_prices(ticker, lookback_days = max(60, round(months_back * 30.4)))
  }, error = function(e) NULL)
}

portfolio_summary <- function(tickers, months_back = 6) {
  if (length(tickers) == 0) return(tibble())
  dfs <- map(tickers, ~safe_pull_one(.x, months_back = months_back))
  names(dfs) <- tickers
  keep <- !map_lgl(dfs, is.null)
  tickers <- tickers[keep]; dfs <- dfs[keep]
  if (length(dfs) == 0) return(tibble())
  
  imap_dfr(dfs, function(df, tk) {
    df <- df |> arrange(date)
    last <- tail(df$adjusted, 1)
    prev <- if (nrow(df) >= 2) df$adjusted[nrow(df) - 1] else NA_real_
    ret1d <- if (is.na(prev)) NA_real_ else (last/prev - 1)
    
    px5  <- if (nrow(df) >= 6) df$adjusted[nrow(df)-5] else NA_real_
    ret5 <- if (is.na(px5)) NA_real_ else (last/px5 - 1)
    px22 <- if (nrow(df) >= 23) df$adjusted[nrow(df)-22] else NA_real_
    ret22<- if (is.na(px22)) NA_real_ else (last/px22 - 1)
    
    tibble(Ticker = tk, Last = last, `1D` = ret1d, `5D` = ret5, `22D` = ret22)
  })
}

portfolio_compare_plot <- function(tickers, months_back = 6) {
  if (length(tickers) == 0) return(ggplot() + theme_void() + labs(title = "No tickers selected"))
  dfs <- map(tickers, ~safe_pull_one(.x, months_back = months_back))
  names(dfs) <- tickers
  keep <- !map_lgl(dfs, is.null)
  tickers <- tickers[keep]; dfs <- dfs[keep]
  if (length(dfs) == 0) return(ggplot() + theme_void() + labs(title = "No data available"))
  
  df_all <- bind_rows(imap(dfs, ~mutate(.x, ticker = .y)))
  df_all <- df_all |>
    group_by(ticker) |>
    mutate(base = first(adjusted), idx = 100 * adjusted / base) |>
    ungroup()
  
  ggplot(df_all, aes(date, idx, group = ticker)) +
    geom_line(linewidth = 0.9) +
    labs(title = "Portfolio Comparison (Indexed = 100)", x = NULL, y = "Index") +
    theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank()) +
    scale_x_date(date_labels = "%b %Y")
}

# ======================= UI =================================================

ui <- page_fluid(
  theme = bs_theme(
    version = 5,
    bootswatch = "minty",
    base_font = font_google("Inter"),
    heading_font = font_google("Plus Jakarta Sans")
  ),
  tags$style(HTML("
    /* Pinterest-style Masonry grid */
    .masonry {
      column-count: 3;
      column-gap: 1.2rem;
    }
    @media (max-width: 1400px){ .masonry{ column-count: 2; } }
    @media (max-width: 900px){  .masonry{ column-count: 1; } }

    .tile {
      break-inside: avoid;
      margin: 0 0 1.2rem 0;
      border-radius: 18px;
      box-shadow: 0 10px 24px rgba(30,30,60,0.08);
      background: #ffffff;
      overflow: hidden;
      border: 1px solid rgba(30,30,60,0.06);
      cursor: pointer;
    }
    .tile-header {
      padding: 14px 18px;
      font-weight: 700;
      letter-spacing: .2px;
      background: linear-gradient(135deg, #f7f8fc 0%, #fefefe 100%);
      border-bottom: 1px solid rgba(30,30,60,0.06);
    }
    .tile-body { padding: 14px 18px; }

    .value-grid { display:flex; gap:12px; }
    .value-box {
      flex:1;
      border-radius:16px;
      padding:14px;
      background: linear-gradient(180deg, #fdfdfd 0%, #fafaff 100%);
      border:1px solid rgba(30,30,60,0.06);
    }
    .value-title { font-weight:600; opacity:.7; font-size:.85rem; }
    .value-number { font-size:1.35rem; font-weight:800; margin-top:2px; }

    .accent-blue  { background: linear-gradient(135deg, #eff7ff, #ffffff); }
    .accent-pink  { background: linear-gradient(135deg, #fff0f6, #ffffff); }
    .accent-mint  { background: linear-gradient(135deg, #f0fff6, #ffffff); }
    .accent-lilac { background: linear-gradient(135deg, #f6f4ff, #ffffff); }
    .accent-sand  { background: linear-gradient(135deg, #fff9ef, #ffffff); }

    .btn-primary { border-radius: 14px !important; box-shadow: 0 8px 16px rgba(0,142,204,0.15); }
    .focus-wrap { max-width: 1200px; margin: 0 auto; }
  ")),
  
  navset_tab(id = "nav",
             nav_panel("Board",
                       layout_sidebar(
                         sidebar = sidebar(
                           width = 360,
                           h3("Forecast Board"),
                           div(class="mb-3", "Click any panel to expand. Add a portfolio to compare tickers."),
                           textInput("ticker", "Primary Ticker (Yahoo)", value = "NVDA", placeholder = "e.g., AAPL, MSFT, TSLA"),
                           selectInput("horizon", "View / Forecast Horizon",
                                       choices = c("1 Day" = "1D", "1 Week" = "1W", "1 Month" = "1M"),
                                       selected = "1W"),
                           radioButtons("chart_type", "Chart Type",
                                        choices = c("Candlesticks", "Line"),
                                        selected = "Candlesticks", inline = TRUE),
                           tags$hr(),
                           strong("Indicators"),
                           checkboxInput("show_bb", "Bollinger Bands", value = TRUE),
                           fluidRow(
                             column(6, numericInput("bb_n", "BB Period (n)", value = 20, min = 5, max = 200, step = 1)),
                             column(6, numericInput("bb_sd", "BB Std Dev", value = 2, min = 1, max = 4, step = 0.5))
                           ),
                           checkboxInput("show_rsi", "RSI panel", value = TRUE),
                           numericInput("rsi_n", "RSI Period (n)", value = 14, min = 5, max = 60, step = 1),
                           tags$hr(),
                           sliderInput("lookback", "History Window (months)", min = 3, max = 60, value = 24, step = 3),
                           actionButton("go", "Update Board", class = "btn btn-primary w-100")
                         ),
                         
                         # Masonry board with clickable tiles
                         div(class = "masonry",
                             
                             # Snapshot
                             div(class = "tile accent-mint", id = "tile_snapshot",
                                 onclick = "Shiny.setInputValue('open_tile', 'snapshot', {priority: 'event'})",
                                 div(class = "tile-header", "Snapshot"),
                                 div(class = "tile-body",
                                     div(class="value-grid",
                                         div(class="value-box", div(class="value-title","Last Price"), div(class="value-number", textOutput("last_price"))),
                                         div(class="value-box", div(class="value-title","1D Change"), div(class="value-number", textOutput("one_day_change"))),
                                         div(class="value-box", div(class="value-title","Ann. Volatility"), div(class="value-number", textOutput("ann_vol"))),
                                         div(class="value-box", div(class="value-title","Model"), div(class="value-number", textOutput("model_name")))
                                     )
                                 )
                             ),
                             
                             # Main chart
                             div(class = "tile accent-blue", id = "tile_chart",
                                 onclick = "Shiny.setInputValue('open_tile', 'chart', {priority: 'event'})",
                                 div(class = "tile-header", "Price · Indicators · Forecast"),
                                 div(class = "tile-body", plotOutput("chart", height = "600px"))
                             ),
                             
                             # Mini panels
                             div(class = "tile accent-sand", id = "tile_minis",
                                 onclick = "Shiny.setInputValue('open_tile', 'minis', {priority: 'event'})",
                                 div(class = "tile-header", "Mini Forecast Panels"),
                                 div(class = "tile-body",
                                     fluidRow(
                                       column(4, plotOutput("plot_1d", height = "220px")),
                                       column(4, plotOutput("plot_1w", height = "220px")),
                                       column(4, plotOutput("plot_1m", height = "220px"))
                                     )
                                 )
                             ),
                             
                             # Forecast table
                             div(class = "tile accent-lilac", id = "tile_table",
                                 onclick = "Shiny.setInputValue('open_tile', 'table', {priority: 'event'})",
                                 div(class = "tile-header", "Forecast Summary"),
                                 div(class = "tile-body", tableOutput("forecast_table"))
                             ),
                             
                             # Portfolio
                             div(class = "tile accent-pink", id = "tile_portfolio",
                                 onclick = "Shiny.setInputValue('open_tile', 'portfolio', {priority: 'event'})",
                                 div(class = "tile-header", "Portfolio"),
                                 div(class = "tile-body",
                                     fluidRow(
                                       column(8, selectizeInput("portfolio_tickers", "Your Tickers",
                                                                choices = NULL, selected = c("NVDA","AAPL"), multiple = TRUE,
                                                                options = list(placeholder = 'Add tickers and press Enter...'))),
                                       column(4, sliderInput("portfolio_months", "Compare Window (months)", min = 1, max = 36, value = 6))
                                     ),
                                     plotOutput("portfolio_plot", height = "260px"),
                                     br(),
                                     tableOutput("portfolio_table"),
                                     div(em("Tip: type a ticker (e.g., AAPL), press Enter to add. Use backspace to remove."))
                                 )
                             )
                         )
                       )
             ),
             
             # ---------------- Focus View ----------------
             nav_panel("Focus",
                       div(class="focus-wrap",
                           br(),
                           actionButton("back_to_board", "← Back to Board", class = "btn btn-primary"),
                           br(), br(),
                           uiOutput("focus_content")
                       )
             )
  )
)

# ======================= Server =============================================

server <- function(input, output, session) {
  
  # For switching panels
  selected_focus <- reactiveVal(NULL)
  
  # Load immediately on start
  hist_data <- eventReactive(input$go, {
    req(nzchar(input$ticker))
    lookback_days <- round(input$lookback * 30.4)
    df <- pull_prices(input$ticker, lookback_days = max(252, lookback_days))
    validate(need(nrow(df) >= 60, "Not enough data returned from Yahoo. Increase history or try another ticker."))
    df
  }, ignoreInit = FALSE)
  
  horizon_steps <- reactive({
    switch(input$horizon, "1D" = 1, "1W" = 5, "1M" = 22, 5)
  })
  
  # Main model for selected horizon (big chart)
  model_out <- reactive({
    df <- hist_data(); req(nrow(df) > 0)
    h  <- horizon_steps()
    res <- fit_and_forecast(df$adjusted, h = h)
    fc_tbl <- prep_fc_tbl(max(df$date), res$fc)
    list(df = df, fit = res$fit, fc_tbl = fc_tbl)
  })
  
  # One-fit, all-horizon forecasts for mini panels + table
  forecasts_all <- reactive({
    df <- hist_data(); req(nrow(df) > 0)
    price_series <- df$adjusted
    fit <- auto.arima(price_series, stepwise = TRUE, approximation = TRUE, seasonal = FALSE)
    
    fc1  <- forecast(fit, h = 1,  level = 80)
    fc5  <- forecast(fit, h = 5,  level = 80)
    fc22 <- forecast(fit, h = 22, level = 80)
    
    list(
      df = df, fit = fit,
      tbl1  = prep_fc_tbl(max(df$date), fc1),
      tbl5  = prep_fc_tbl(max(df$date), fc5),
      tbl22 = prep_fc_tbl(max(df$date), fc22),
      summary_tbl = bind_rows(
        summarise_forecast(fc1,  "1-Day Ahead"),
        summarise_forecast(fc5,  "1-Week Ahead (5D)"),
        summarise_forecast(fc22, "1-Month Ahead (22D)")
      )
    )
  })
  
  # ---------------- Board Plots & Table -------------------------------------
  
  output$chart <- renderPlot({
    mo <- model_out()
    df <- mo$df; req(nrow(df) > 1)      # need at least 2 points
    fc_tbl <- mo$fc_tbl
    
    window_days <- switch(input$horizon, "1D" = 30, "1W" = 90, "1M" = 180, 90)
    df_view <- df |> dplyr::filter(date >= (max(df$date) - window_days))
    req(nrow(df_view) > 1)              # avoid single-point line warnings
    
    inds <- compute_indicators(
      df_view = df_view, bb_n = input$bb_n, bb_sd = input$bb_sd, rsi_n = input$rsi_n
    )
    
    p_main <- make_main_plot(
      df_view = df_view, fc_tbl = fc_tbl, chart_type = input$chart_type,
      ticker = input$ticker,
      horizon_label = switch(input$horizon, "1D"="1-Day", "1W"="1-Week", "1M"="1-Month"),
      show_bb = isTRUE(input$show_bb),
      bb_tbl = if (isTRUE(input$show_bb) && !is.null(inds$bb) && nrow(inds$bb) > 0) inds$bb else NULL
    )
    
    if (isTRUE(input$show_rsi)) {
      p_main / make_rsi_plot(inds$rsi) + patchwork::plot_layout(heights = c(3, 1))
    } else {
      p_main
    }
  })
  
  output$plot_1d <- renderPlot({
    fa <- forecasts_all(); req(nrow(fa$df) > 1)
    make_mini_plot(fa$df, fa$tbl1, "1-Day Ahead", 60)
  })
  output$plot_1w <- renderPlot({
    fa <- forecasts_all(); req(nrow(fa$df) > 1)
    make_mini_plot(fa$df, fa$tbl5, "1-Week Ahead (5D)", 90)
  })
  output$plot_1m <- renderPlot({
    fa <- forecasts_all(); req(nrow(fa$df) > 1)
    make_mini_plot(fa$df, fa$tbl22, "1-Month Ahead (22D)", 120)
  })
  
  output$forecast_table <- renderTable({
    fa <- forecasts_all(); req(nrow(fa$summary_tbl) > 0)
    fa$summary_tbl %>%
      mutate(
        Mean_Price = dollar(Mean_Price),
        Lower_80   = dollar(Lower_80),
        Upper_80   = dollar(Upper_80)
      )
  }, striped = TRUE, bordered = TRUE, align = "c")
  
  # Snapshot numbers
  output$last_price <- renderText({
    st <- calc_quick_stats(hist_data()); if (is.na(st$last_price)) "-" else dollar(st$last_price)
  })
  output$one_day_change <- renderText({
    st <- calc_quick_stats(hist_data()); if (is.na(st$daily_change)) "-" else percent(st$daily_change, accuracy = 0.01)
  })
  output$ann_vol <- renderText({
    st <- calc_quick_stats(hist_data()); if (is.na(st$ann_vol)) "-" else percent(st$ann_vol, accuracy = 0.1)
  })
  output$model_name <- renderText({
    mo <- model_out(); glue("{class(mo$fit)[1]}")
  })
  
  # ---------------- Portfolio -------------------------------------------------
  
  output$portfolio_plot <- renderPlot({
    tickers <- input$portfolio_tickers %||% character()
    portfolio_compare_plot(tickers, months_back = input$portfolio_months %||% 6)
  })
  
  output$portfolio_table <- renderTable({
    tickers <- input$portfolio_tickers %||% character()
    tbl <- portfolio_summary(tickers, months_back = input$portfolio_months %||% 6)
    if (!nrow(tbl)) return(tibble())
    tbl %>%
      mutate(Last = dollar(Last),
             `1D` = percent(`1D`, accuracy = 0.01),
             `5D` = percent(`5D`, accuracy = 0.01),
             `22D`= percent(`22D`, accuracy = 0.01))
  }, striped = TRUE, bordered = TRUE, align = "c")
  
  # ---------------- Focus logic ----------------------------------------------
  
  observeEvent(input$open_tile, {
    selected_focus(input$open_tile)
    updateTabsetPanel(session, "nav", selected = "Focus")
  })
  
  observeEvent(input$back_to_board, {
    updateTabsetPanel(session, "nav", selected = "Board")
  })
  
  output$focus_content <- renderUI({
    key <- selected_focus()
    req(key)
    if (key == "snapshot") {
      tagList(
        h2("Snapshot"),
        div(class="value-grid",
            div(class="value-box", div(class="value-title","Last Price"), div(class="value-number", textOutput("last_price"))),
            div(class="value-box", div(class="value-title","1D Change"), div(class="value-number", textOutput("one_day_change"))),
            div(class="value-box", div(class="value-title","Ann. Volatility"), div(class="value-number", textOutput("ann_vol"))),
            div(class="value-box", div(class="value-title","Model"), div(class="value-number", textOutput("model_name")))
        )
      )
    } else if (key == "chart") {
      tagList(
        h2("Price · Indicators · Forecast"),
        plotOutput("chart", height = "900px")
      )
    } else if (key == "minis") {
      tagList(
        h2("Mini Forecast Panels"),
        fluidRow(
          column(4, plotOutput("plot_1d", height = "320px")),
          column(4, plotOutput("plot_1w", height = "320px")),
          column(4, plotOutput("plot_1m", height = "320px"))
        )
      )
    } else if (key == "table") {
      tagList(
        h2("Forecast Summary"),
        tableOutput("forecast_table")
      )
    } else if (key == "portfolio") {
      tagList(
        h2("Portfolio"),
        fluidRow(
          column(8, selectizeInput("portfolio_tickers_focus", "Your Tickers",
                                   choices = NULL, selected = isolate(input$portfolio_tickers),
                                   multiple = TRUE,
                                   options = list(placeholder = 'Add tickers and press Enter...'))),
          column(4, sliderInput("portfolio_months_focus", "Compare Window (months)",
                                min = 1, max = 36, value = isolate(input$portfolio_months %||% 6)))
        ),
        plotOutput("portfolio_plot_focus", height = "520px"),
        br(),
        tableOutput("portfolio_table_focus")
      )
    }
  })
  
  # Keep portfolio controls in Focus view in sync with Board (and vice versa)
  observeEvent(input$portfolio_tickers, {
    updateSelectizeInput(session, "portfolio_tickers_focus", selected = input$portfolio_tickers, server = TRUE)
  }, ignoreInit = TRUE)
  
  observeEvent(input$portfolio_months, {
    updateSliderInput(session, "portfolio_months_focus", value = input$portfolio_months)
  }, ignoreInit = TRUE)
  
  observeEvent(input$portfolio_tickers_focus, {
    updateSelectizeInput(session, "portfolio_tickers", selected = input$portfolio_tickers_focus, server = TRUE)
  }, ignoreInit = TRUE)
  
  observeEvent(input$portfolio_months_focus, {
    updateSliderInput(session, "portfolio_months", value = input$portfolio_months_focus)
  }, ignoreInit = TRUE)
  
  output$portfolio_plot_focus <- renderPlot({
    tickers <- input$portfolio_tickers_focus %||% input$portfolio_tickers %||% character()
    months  <- input$portfolio_months_focus %||% input$portfolio_months %||% 6
    portfolio_compare_plot(tickers, months_back = months)
  })
  
  output$portfolio_table_focus <- renderTable({
    tickers <- input$portfolio_tickers_focus %||% input$portfolio_tickers %||% character()
    months  <- input$portfolio_months_focus %||% input$portfolio_months %||% 6
    tbl <- portfolio_summary(tickers, months_back = months)
    if (!nrow(tbl)) return(tibble())
    tbl %>%
      mutate(Last = dollar(Last),
             `1D` = percent(`1D`, accuracy = 0.01),
             `5D` = percent(`5D`, accuracy = 0.01),
             `22D`= percent(`22D`, accuracy = 0.01))
  }, striped = TRUE, bordered = TRUE, align = "c")
}

shinyApp(ui, server)