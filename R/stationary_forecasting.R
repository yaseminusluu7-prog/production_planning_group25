# R/stationary_forecasting.R
library(shiny)

stationary_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("Stationary Series Forecasting"),
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Data (.xlsx, .xls, .csv)", accept = c(".xlsx", ".xls", ".csv")),
        helpText("Headings in the first row, one column per series. Sample data is used until a file is uploaded."),
        selectInput(ns("col"), "Select Demand Column", choices = NULL),
        hr(),
        selectInput(ns("method"), "Select Method",
                    choices = c("Moving Average" = "ma",
                                "Weighted Moving Average" = "wma",
                                "Simple Exponential Smoothing (SES)" = "ses",
                                "Seasonal Factors (Quick & Dirty)" = "qnd")),
        
        # Method-specific inputs
        conditionalPanel(
          condition = sprintf("input['%s'] == 'ma'", ns("method")),
          radioButtons(ns("ma_opt"), "Parameter Selection",
                       choices = c("Manual N" = "manual", "Find Best N" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("ma_opt")),
            numericInput(ns("ma_n"), "N (Window Size)", value = 3, min = 1, step = 1)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'auto'", ns("ma_opt")),
            selectInput(ns("ma_crit"), "Optimization Criterion", choices = c("MAD", "MSE", "MAPE"))
          )
        ),
        
        conditionalPanel(
          condition = sprintf("input['%s'] == 'wma'", ns("method")),
          radioButtons(ns("wma_opt"), "Weight Selection",
                       choices = c("Manual Weights" = "manual", "Find Best Weights" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("wma_opt")),
            textInput(ns("wma_weights"), "Weights (comma-separated, most recent period first)", value = "0.5, 0.3, 0.2"),
            helpText("Use a decimal point. Weights are normalized automatically to sum to 1.")
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'auto'", ns("wma_opt")),
            numericInput(ns("wma_k"), "Number of Weights (2 to 5)", value = 3, min = 2, max = 5, step = 1),
            selectInput(ns("wma_crit"), "Criterion to Minimize", choices = c("MSE", "MAD", "MAPE")),
            helpText("Tests every weight combination in steps of 0.05.")
          )
        ),
        
        conditionalPanel(
          condition = sprintf("input['%s'] == 'ses'", ns("method")),
          radioButtons(ns("ses_opt"), "Alpha Selection",
                       choices = c("Manual Alpha" = "manual", "Find Best Alpha" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("ses_opt")),
            sliderInput(ns("ses_alpha"), "Smoothing Parameter (Alpha)", min = 0.01, max = 0.99, value = 0.2, step = 0.01)
          ),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'auto'", ns("ses_opt")),
            selectInput(ns("ses_crit"), "Criterion to Minimize", choices = c("MSE", "MAD", "MAPE"))
          ),
          radioButtons(ns("ses_init_opt"), "Initial Level (first forecast)",
                       choices = c("Fit Linear Regression" = "reg", "Enter Manually" = "manual", "Use First Observation" = "first")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("ses_init_opt")),
            numericInput(ns("ses_init_val"), "Initial Level Value", value = 100)
          )
        ),
        
        conditionalPanel(
          condition = sprintf("input['%s'] == 'qnd'", ns("method")),
          numericInput(ns("qnd_season_len"), "Number of Seasons per Cycle (e.g. 4 for quarterly, 12 for monthly)", value = 4, min = 2, step = 1),
          helpText("Each demand is divided by the overall mean, then the ratios of the same season are averaged.")
        ),
        numericInput(ns("horizon"), "Forecast Horizon (periods ahead)", value = 4, min = 1, max = 24, step = 1)
      ),
      
      forecast_main_panel(ns)
    )
  )
}

# Moving average forecast: F[t] = mean of the previous N demands
ma_forecast <- function(y, N) {
  f <- rep(NA_real_, length(y))
  for (t in (N + 1):length(y)) f[t] <- mean(y[(t - N):(t - 1)])
  f
}

# Matrix of lagged demands: row t holds y[t-1], y[t-2], ..., y[t-k] (most recent first)
lag_matrix <- function(y, k) {
  sapply(1:k, function(l) c(rep(NA_real_, l), y[seq_len(length(y) - l)]))
}

# Weighted moving average, w[1] belongs to the most recent period
wma_forecast <- function(y, w) as.numeric(lag_matrix(y, length(w)) %*% w)

# All k-weight combinations that sum to 1 on a grid of the given step
weight_grid <- function(k, step = 0.05) {
  units <- round(1 / step)
  g <- as.matrix(expand.grid(rep(list(0:units), k - 1)))
  g <- g[rowSums(g) <= units, , drop = FALSE]
  unname(cbind(g, units - rowSums(g))) / units
}

best_wma_weights <- function(y, k, criterion = "MSE") {
  W <- weight_grid(k)
  fits <- lag_matrix(y, k) %*% t(W)          # one column of forecasts per combination
  score <- apply(fits, 2, function(f) error_values(y, f)[[criterion]])
  W[which.min(score), ]
}

# Simple exponential smoothing: F[t] = alpha * D[t-1] + (1 - alpha) * F[t-1]
ses_forecast <- function(y, alpha, level) {
  n <- length(y)
  f <- numeric(n + 1)
  f[1] <- level
  for (t in 1:n) f[t + 1] <- alpha * y[t] + (1 - alpha) * f[t]
  list(f = f[1:n], nxt = f[n + 1])
}

# Quick and dirty seasonal factors:
# 1) overall mean, 2) demand / mean, 3) average the ratios of the same season.
quick_dirty_factors <- function(y, L) {
  season <- (seq_along(y) - 1) %% L + 1
  factors <- as.numeric(tapply(y / mean(y), season, mean))
  factors * L / sum(factors)                 # the factors add up to the season length
}

stationary_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Uploaded (or sample) data and the selected numeric series
    series <- forecast_data_server(input, session, min_length = 3)
    
    # Computation logic
    results <- reactive(show_errors({
      y <- series()
      n_obs <- length(y)
      h <- min(24, p45_num(input$horizon, "Forecast horizon", positive = TRUE, whole = TRUE))
      method <- input$method
      factors <- NULL
      
      if (method == "ma") {
        if (input$ma_opt == "manual") {
          N <- p45_num(input$ma_n, "N", positive = TRUE, whole = TRUE)
          p45_check(N < n_obs, paste("N must be smaller than the number of periods,", n_obs))
        } else {
          # Try every N up to 10 and keep the lowest error
          cand <- 1:min(10, n_obs - 2)
          score <- sapply(cand, function(k) error_values(y, ma_forecast(y, k))[[input$ma_crit]])
          N <- cand[which.min(score)]
        }
        forecast <- ma_forecast(y, N)
        future <- rep(mean(tail(y, N)), h)   # stationary series: same forecast for all future periods
        param_info <- paste0("Moving Average (N = ", N, ")")
        
      } else if (method == "wma") {
        if (input$wma_opt == "manual") {
          w <- p45_num(unlist(strsplit(input$wma_weights, ",")), "Weights")
          p45_check(sum(w) > 0, "At least one weight must be positive.")
          w <- w / sum(w)
        } else {
          k <- p45_num(input$wma_k, "Number of weights", positive = TRUE, whole = TRUE)
          p45_check(k >= 2 && k <= 5, "Choose between 2 and 5 weights.")
          p45_check(n_obs >= k + 2, "The series is too short for this number of weights.")
          w <- best_wma_weights(y, k, input$wma_crit)
        }
        p45_check(length(w) < n_obs, "The series is too short for this number of weights.")
        forecast <- wma_forecast(y, w)
        future <- rep(sum(rev(tail(y, length(w))) * w), h)
        param_info <- paste0("Weighted Moving Average (Weights, most recent first: ", paste(round(w, 3), collapse = ", "), ")")
        
      } else if (method == "ses") {
        # Initial value
        init_level <- switch(input$ses_init_opt,
          reg = calc_initial_level_trend(y)$level,
          manual = p45_num(input$ses_init_val, "Initial level", signed = TRUE),
          y[1])
        if (input$ses_opt == "manual") {
          alpha <- input$ses_alpha
        } else {
          grid <- seq(0.01, 0.99, by = 0.01)
          score <- sapply(grid, function(a) error_values(y, ses_forecast(y, a, init_level)$f)[[input$ses_crit]])
          alpha <- grid[which.min(score)]
        }
        fit <- ses_forecast(y, alpha, init_level)
        forecast <- fit$f
        future <- rep(fit$nxt, h)
        param_info <- paste0("SES (Alpha = ", round(alpha, 3), ", Initial Level = ", round(init_level, 2), ")")
        
      } else {
        L <- p45_num(input$qnd_season_len, "Seasons per cycle", positive = TRUE, whole = TRUE)
        p45_check(L >= 2 && n_obs >= L, "Quick and dirty factors need at least one full cycle of two or more seasons.")
        factors <- quick_dirty_factors(y, L)
        season <- function(t) (t - 1) %% L + 1
        forecast <- mean(y) * factors[season(1:n_obs)]
        future <- mean(y) * factors[season(n_obs + 1:h)]
        param_info <- paste0("Seasonal Factors (Quick & Dirty, Cycle Length = ", L, ")")
      }
      
      list(actual = y, forecast = forecast, future = future, param_info = param_info, factors = factors)
    }))
    
    render_forecast_outputs(output, results)
    output$factor_box <- renderUI({
      req(!is.null(results()$factors))
      tagList(h4("Seasonal Factors"), tableOutput(ns("factor_table")))
    })
  })
}
