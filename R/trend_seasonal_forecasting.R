# R/trend_seasonal_forecasting.R
library(shiny)

trend_seasonal_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("Trend & Seasonal Series Forecasting"),
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Data (.xlsx, .xls, .csv)", accept = c(".xlsx", ".xls", ".csv")),
        helpText("Headings in the first row, one column per series. Sample data is used until a file is uploaded."),
        selectInput(ns("col"), "Select Demand Column", choices = NULL),
        hr(),
        selectInput(ns("method"), "Select Method",
                    choices = c("Holt's Method (Double Exponential)" = "holt",
                                "Seasonal Decomposition (Moving Average)" = "decomp",
                                "Winters' Method (Holt-Winters)" = "winters")),
        
        # Holt inputs
        conditionalPanel(
          condition = sprintf("input['%s'] == 'holt'", ns("method")),
          radioButtons(ns("holt_param_opt"), "Parameters (Alpha, Beta)",
                       choices = c("Manual" = "manual", "Find Best (minimum MSE)" = "auto")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("holt_param_opt")),
            sliderInput(ns("holt_alpha"), "Level Smoothing (Alpha)", min = 0.01, max = 0.99, value = 0.2, step = 0.01),
            sliderInput(ns("holt_beta"), "Trend Smoothing (Beta)", min = 0.01, max = 0.99, value = 0.1, step = 0.01)
          ),
          radioButtons(ns("holt_init_opt"), "Initial Values (Level & Trend)",
                       choices = c("Fit Linear Regression" = "reg", "Enter Manually" = "manual")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("holt_init_opt")),
            numericInput(ns("holt_init_level"), "Initial Level (L0, at period 0)", value = 100),
            numericInput(ns("holt_init_trend"), "Initial Slope (T0)", value = 0)
          )
        ),
        
        # Seasonal Decomposition inputs
        conditionalPanel(
          condition = sprintf("input['%s'] == 'decomp'", ns("method")),
          numericInput(ns("decomp_m"), "Seasonality Period (m)", value = 4, min = 2, step = 1),
          selectInput(ns("decomp_type"), "Decomposition Type", choices = c("Multiplicative" = "mult", "Additive" = "add"))
        ),
        
        # Winters inputs
        conditionalPanel(
          condition = sprintf("input['%s'] == 'winters'", ns("method")),
          numericInput(ns("winters_m"), "Seasonality Period (m)", value = 4, min = 2, step = 1),
          selectInput(ns("winters_type"), "Model Type", choices = c("Additive" = "additive", "Multiplicative" = "multiplicative")),
          radioButtons(ns("winters_param_opt"), "Parameters (Alpha, Beta, Gamma)",
                       choices = c("Find Best (minimum MSE)" = "auto", "Manual" = "manual")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("winters_param_opt")),
            sliderInput(ns("w_alpha"), "Alpha (Level)", min = 0.01, max = 0.99, value = 0.2, step = 0.01),
            sliderInput(ns("w_beta"), "Beta (Trend)", min = 0.01, max = 0.99, value = 0.1, step = 0.01),
            sliderInput(ns("w_gamma"), "Gamma (Season)", min = 0.01, max = 0.99, value = 0.1, step = 0.01)
          ),
          radioButtons(ns("winters_init_opt"), "Initial Level & Trend",
                       choices = c("Fit Linear Regression" = "reg", "Enter Manually" = "manual", "Default Heuristic" = "default")),
          conditionalPanel(
            condition = sprintf("input['%s'] == 'manual'", ns("winters_init_opt")),
            numericInput(ns("winters_init_l"), "Initial Level (L0, at period 0)", value = 100),
            numericInput(ns("winters_init_b"), "Initial Slope (b0)", value = 1)
          ),
          helpText("The initial seasonal factors come from the first two cycles. Forecasts start in the second cycle.")
        ),
        numericInput(ns("horizon"), "Forecast Horizon (periods ahead)", value = 4, min = 1, max = 24, step = 1)
      ),
      
      forecast_main_panel(ns)
    )
  )
}

# Holt's method. L0 and T0 are the level and slope at period 0.
holt_forecast <- function(y, a, b, L0, T0) {
  f <- numeric(length(y))
  L <- L0
  Tt <- T0
  for (t in seq_along(y)) {
    f[t] <- L + Tt                              # one-step-ahead forecast
    L_new <- a * y[t] + (1 - a) * (L + Tt)      # new level
    Tt <- b * (L_new - L) + (1 - b) * Tt        # new slope
    L <- L_new
  }
  list(f = f, level = L, slope = Tt)
}

# Winters' method. stats::HoltWinters starts forecasting in the second cycle and
# expects the level at the END of the first cycle, so L0 is moved m periods ahead.
winters_fit <- function(y, m, type, L0 = NULL, b0 = NULL, a = NULL, b = NULL, g = NULL) {
  y_ts <- ts(y, frequency = m)
  l_start <- if (!is.null(L0)) L0 + m * b0
  run <- function(a, b, g) {
    HoltWinters(y_ts, alpha = a, beta = b, gamma = g, seasonal = type, l.start = l_start, b.start = b0)
  }
  if (!is.null(a)) return(run(a, b, g))
  # Optimize the three constants. If the optimizer fails, use a grid search.
  fit <- tryCatch(suppressWarnings(run(NULL, NULL, NULL)), error = function(e) NULL)
  if (is.null(fit) || !is.finite(fit$SSE)) {
    grid <- expand.grid(a = seq(0.1, 0.9, 0.2), b = seq(0.1, 0.9, 0.2), g = seq(0.1, 0.9, 0.2))
    sse <- mapply(function(a, b, g) run(a, b, g)$SSE, grid$a, grid$b, grid$g)
    best <- grid[which.min(sse), ]
    fit <- run(best$a, best$b, best$g)
  }
  fit
}

trend_seasonal_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Uploaded (or sample) data and the selected numeric series
    series <- forecast_data_server(input, session, min_length = 4)
    
    results <- reactive(show_errors({
      y <- series()
      n_obs <- length(y)
      h <- min(24, p45_num(input$horizon, "Forecast horizon", positive = TRUE, whole = TRUE))
      method <- input$method
      forecast <- rep(NA_real_, n_obs)
      factors <- NULL
      
      # Season length check used by both seasonal methods
      season_length <- function(value) {
        m <- p45_num(value, "Seasonality period", positive = TRUE, whole = TRUE)
        p45_check(m >= 2, "The seasonality period must be at least 2.")
        p45_check(n_obs >= 2 * m, paste("This method needs at least two full cycles,", 2 * m, "periods."))
        m
      }
      
      if (method == "holt") {
        # Initial Level & Trend
        if (input$holt_init_opt == "reg") {
          reg_init <- calc_initial_level_trend(y, p = min(6, n_obs))
          L0 <- reg_init$level
          T0 <- reg_init$slope
        } else {
          L0 <- p45_num(input$holt_init_level, "Initial level", signed = TRUE)
          T0 <- p45_num(input$holt_init_trend, "Initial slope", signed = TRUE)
        }
        
        if (input$holt_param_opt == "manual") {
          alpha <- input$holt_alpha
          beta <- input$holt_beta
        } else {
          # Grid search over alpha and beta
          grid <- expand.grid(a = seq(0.05, 0.95, by = 0.05), b = seq(0.05, 0.95, by = 0.05))
          mse <- mapply(function(a, b) mean((y - holt_forecast(y, a, b, L0, T0)$f)^2), grid$a, grid$b)
          alpha <- grid$a[which.min(mse)]
          beta <- grid$b[which.min(mse)]
        }
        
        fit <- holt_forecast(y, alpha, beta, L0, T0)
        forecast <- fit$f
        future <- fit$level + (1:h) * fit$slope
        param_info <- paste0("Holt's Method (Alpha = ", round(alpha, 2), ", Beta = ", round(beta, 2),
                             ", L0 = ", round(L0, 2), ", T0 = ", round(T0, 2), ")")
        
      } else if (method == "decomp") {
        m <- season_length(input$decomp_m)
        d_type <- input$decomp_type
        
        # Classical decomposition with centred moving averages
        decomp_obj <- decompose(ts(y, frequency = m), type = if (d_type == "mult") "multiplicative" else "additive")
        factors <- decomp_obj$figure
        
        # Fit a line to the moving-average trend and extend it
        trend_data <- data.frame(t = 1:n_obs, trend = as.numeric(decomp_obj$trend))
        trend_fit <- lm(trend ~ t, data = trend_data, na.action = na.omit)
        trend_line <- unname(predict(trend_fit, newdata = data.frame(t = 1:(n_obs + h))))
        season <- factors[(0:(n_obs + h - 1)) %% m + 1]
        all_f <- if (d_type == "mult") trend_line * season else trend_line + season
        forecast <- all_f[1:n_obs]
        future <- all_f[n_obs + 1:h]
        param_info <- paste0("Seasonal Decomposition (", if (d_type == "mult") "Multiplicative" else "Additive", ", m = ", m, ")")
        
      } else {
        m <- season_length(input$winters_m)
        w_type <- input$winters_type
        p45_check(w_type == "additive" || all(y > 0), "The multiplicative model needs positive demand in every period.")
        
        # Initial values: regression on the first two cycles, manual, or the R default
        L0 <- NULL
        b0 <- NULL
        if (input$winters_init_opt == "reg") {
          reg_init <- calc_initial_level_trend(y, p = 2 * m)
          L0 <- reg_init$level
          b0 <- reg_init$slope
        } else if (input$winters_init_opt == "manual") {
          L0 <- p45_num(input$winters_init_l, "Initial level", signed = TRUE)
          b0 <- p45_num(input$winters_init_b, "Initial slope", signed = TRUE)
        }
        
        manual <- input$winters_param_opt == "manual"
        hw_fit <- winters_fit(y, m, w_type, L0, b0,
                              if (manual) input$w_alpha, if (manual) input$w_beta, if (manual) input$w_gamma)
        
        # Fitted values start in the second cycle
        fitted_vals <- hw_fit$fitted[, "xhat"]
        forecast[(n_obs - length(fitted_vals) + 1):n_obs] <- fitted_vals
        future <- as.numeric(predict(hw_fit, n.ahead = h))
        # The last m seasonal states belong to the periods after the data. Put season 1 first.
        s_last <- unname(hw_fit$coefficients[paste0("s", 1:m)])
        factors <- s_last[order((n_obs + 0:(m - 1)) %% m)]
        param_info <- paste0("Winters' Method (", tools::toTitleCase(w_type),
                             ", Alpha = ", round(hw_fit$alpha, 2), ", Beta = ", round(hw_fit$beta, 2),
                             ", Gamma = ", round(hw_fit$gamma, 2),
                             if (!is.null(L0)) paste0(", L0 = ", round(L0, 2), ", b0 = ", round(b0, 2)), ")")
      }
      
      list(actual = y, forecast = forecast, future = future, param_info = param_info, factors = factors)
    }))
    
    render_forecast_outputs(output, results)
    output$factor_box <- renderUI({
      req(!is.null(results()$factors))
      tagList(h4(if (input$method == "winters") "Final Seasonal Factors" else "Seasonal Factors"),
              tableOutput(ns("factor_table")))
    })
  })
}
