# R/box_jenkins_forecasting.R
library(shiny)

box_jenkins_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("Box-Jenkins (ARIMA) Forecasting"),
    sidebarLayout(
      sidebarPanel(
        fileInput(ns("file"), "Upload Data (.xlsx, .xls, .csv)", accept = c(".xlsx", ".xls", ".csv")),
        helpText("Headings in the first row, one column per series. Sample data is used until a file is uploaded."),
        selectInput(ns("col"), "Select Demand Column", choices = NULL),
        hr(),
        selectInput(ns("bj_model_type"), "Model Family",
                    choices = c("AR(p)" = "ar",
                                "MA(q)" = "ma",
                                "ARMA(p, q)" = "arma",
                                "ARIMA(p, d, q)" = "arima",
                                "Find Best Order (minimum AIC)" = "auto")),
        
        # Order specifications
        conditionalPanel(
          condition = sprintf("input['%s'] == 'ar'", ns("bj_model_type")),
          numericInput(ns("order_p_ar"), "AR Order (p)", value = 1, min = 1, max = 5)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'ma'", ns("bj_model_type")),
          numericInput(ns("order_q_ma"), "MA Order (q)", value = 1, min = 1, max = 5)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'arma'", ns("bj_model_type")),
          numericInput(ns("order_p_arma"), "AR Order (p)", value = 1, min = 1, max = 5),
          numericInput(ns("order_q_arma"), "MA Order (q)", value = 1, min = 1, max = 5)
        ),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'arima'", ns("bj_model_type")),
          numericInput(ns("order_p_arima"), "AR Order (p)", value = 1, min = 0, max = 5),
          numericInput(ns("order_d_arima"), "Differencing (d)", value = 1, min = 0, max = 2),
          numericInput(ns("order_q_arima"), "MA Order (q)", value = 1, min = 0, max = 5)
        ),
        
        conditionalPanel(
          condition = sprintf("input['%s'] == 'auto'", ns("bj_model_type")),
          helpText("d is the difference order (0 to 2) with the smallest standard deviation. Then p and q (0 to 3) are chosen by AIC.")
        ),
        checkboxInput(ns("include_mean"), "Include Intercept / Mean (used only when d = 0)", value = TRUE),
        numericInput(ns("forecast_horizon"), "Forecast Horizon (periods ahead)", value = 3, min = 1, max = 12)
      ),
      
      mainPanel(
        h3(textOutput(ns("model_summary_title"))),
        plotOutput(ns("forecast_plot")),
        hr(),
        h4("Identification: ACF & PACF"),
        plotOutput(ns("acf_pacf_plot"), height = "280px"),
        hr(),
        fluidRow(
          column(6,
                 h4("Parameter Estimates & Model Summary"),
                 verbatimTextOutput(ns("model_estimates")),
                 h4("Error Measures (In-sample Fitted)"),
                 tableOutput(ns("error_table"))
          ),
          column(6,
                 h4("Forecasts Table"),
                 div(style = "max-height: 380px; overflow-y: auto;", tableOutput(ns("forecast_table")))
          )
        )
      )
    )
  )
}

# Fit one ARIMA order. If the default start values fail, use full maximum likelihood.
fit_arima <- function(y, order, include_mean = TRUE) {
  tryCatch(
    arima(y, order = order, include.mean = include_mean),
    error = function(e) tryCatch(
      arima(y, order = order, include.mean = include_mean, method = "ML"),
      error = function(e2) stop("This model could not be estimated for the series. Try a lower order or another d.", call. = FALSE)
    )
  )
}

# AIC values are comparable only for the same d, so d is fixed first.
choose_arima_order <- function(y, include_mean = TRUE) {
  spread <- sapply(0:2, function(d) sd(if (d == 0) y else diff(y, differences = d)))
  d <- which.min(spread) - 1
  grid <- expand.grid(p = 0:3, q = 0:3)
  aic <- mapply(function(p, q) {
    tryCatch(suppressWarnings(fit_arima(y, c(p, d, q), include_mean)$aic), error = function(e) Inf)
  }, grid$p, grid$q)
  c(grid$p[which.min(aic)], d, grid$q[which.min(aic)])
}

box_jenkins_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Uploaded (or sample) data and the selected numeric series
    series <- forecast_data_server(input, session, min_length = 8)
    
    # Order (p, d, q) of the selected model family
    model_order <- reactive(show_errors({
      y <- series()
      whole <- function(value, name) p45_num(value, name, whole = TRUE)
      ord <- switch(input$bj_model_type,
        ar = c(whole(input$order_p_ar, "p"), 0, 0),
        ma = c(0, 0, whole(input$order_q_ma, "q")),
        arma = c(whole(input$order_p_arma, "p"), 0, whole(input$order_q_arma, "q")),
        arima = c(whole(input$order_p_arima, "p"), whole(input$order_d_arima, "d"), whole(input$order_q_arima, "q")),
        auto = choose_arima_order(y, input$include_mean))
      p45_check(ord[2] <= 2, "Use a difference order d of 0, 1 or 2.")
      ord
    }))
    
    # Model fitting
    fit_model <- reactive(show_errors({
      y <- series()
      ord <- model_order()
      p45_check(length(y) > sum(ord) + 3, "The series is too short for this model order.")
      fit <- fit_arima(y, ord, input$include_mean)
      m_name <- switch(input$bj_model_type,
        ar = paste0("AR(", ord[1], ")"),
        ma = paste0("MA(", ord[3], ")"),
        arma = paste0("ARMA(", ord[1], ", ", ord[3], ")"),
        paste0("ARIMA(", paste(ord, collapse = ", "), ")"))
      if (input$bj_model_type == "auto") m_name <- paste("Best order:", m_name)
      
      # Predictions
      h <- min(24, p45_num(input$forecast_horizon, "Forecast horizon", positive = TRUE, whole = TRUE))
      pred <- predict(fit, n.ahead = h)
      
      # Fitted values: y - residuals
      fitted_vals <- y - residuals(fit)
      
      list(fit = fit, model_name = m_name, fitted = fitted_vals, pred = pred, actual = y, h = h)
    }))
    
    output$model_summary_title <- renderText({
      res <- fit_model()
      next_val <- round(as.numeric(res$pred$pred)[1], 2)
      paste0(res$model_name, " | Next Period Forecast: ", next_val)
    })
    
    output$forecast_plot <- renderPlot({
      res <- fit_model()
      y <- res$actual
      n <- length(y)
      h <- res$h
      f_vals <- as.numeric(res$pred$pred)
      
      se_vals <- as.numeric(res$pred$se)
      ylim <- extendrange(c(y, as.numeric(res$fitted), f_vals - 1.96 * se_vals, f_vals + 1.96 * se_vals), f = 0.12)
      
      plot(1:n, y, type = "b", pch = 16, col = "grey30", lwd = 2,
           xlim = c(1, n + h), ylim = ylim,
           xlab = "Period", ylab = "Demand",
           main = paste("Forecasts from", res$model_name))
      lines(1:n, res$fitted, type = "l", col = "#3182CE", lwd = 2, lty = 2)
      lines((n + 1):(n + h), f_vals, type = "b", pch = 18, col = "#E53E3E", lwd = 2, lty = 1)
      
      # 95% prediction interval
      lines((n + 1):(n + h), f_vals + 1.96 * se_vals, lty = 3, col = "#E53E3E")
      lines((n + 1):(n + h), f_vals - 1.96 * se_vals, lty = 3, col = "#E53E3E")
      
      legend("topleft", legend = c("Actual Demand", "In-sample Fitted", "Out-of-sample Forecast", "95% Prediction Interval"),
             col = c("grey30", "#3182CE", "#E53E3E", "#E53E3E"),
             pch = c(16, NA, 18, NA), lty = c(1, 2, 1, 3), bty = "n", ncol = 2)
    })
    
    output$acf_pacf_plot <- renderPlot({
      y <- series()
      d <- model_order()[2]
      # The orders p and q are read from the differenced series when d > 0
      if (d > 0) y <- diff(y, differences = d)
      label <- if (d > 0) paste0("series differenced ", d, "x") else "original series"
      par(mfrow = c(1, 2))
      acf(y, main = paste("ACF,", label), lag.max = min(20, length(y) - 1))
      pacf(y, main = paste("PACF,", label), lag.max = min(20, length(y) - 1))
    })
    
    output$model_estimates <- renderPrint({
      res <- fit_model()
      est <- coef(res$fit)
      se <- sqrt(diag(res$fit$var.coef))
      cat("Model:", res$model_name, "\n\n")
      if (length(est) > 0) {
        print(round(data.frame(Estimate = est, Std_Error = se, t_value = est / se), 4))
        if ("intercept" %in% names(est)) cat("\nThe intercept is the estimated mean of the series.\n")
      } else {
        cat("The model has no coefficients (random walk).\n")
      }
      cat("\nResidual variance:", round(res$fit$sigma2, 3),
          "\nLog-likelihood:", round(as.numeric(res$fit$loglik), 2),
          "\nAIC:", round(AIC(res$fit), 2), "  BIC:", round(BIC(res$fit), 2), "\n")
    })
    
    output$error_table <- renderTable({
      res <- fit_model()
      calc_error_measures(res$actual, res$fitted)
    })
    
    output$forecast_table <- renderTable({
      res <- fit_model()
      y <- res$actual
      n <- length(y)
      h <- res$h
      
      # Future forecasts
      f_vals <- round(as.numeric(res$pred$pred), 2)
      se_vals <- round(as.numeric(res$pred$se), 2)
      lower95 <- round(f_vals - 1.96 * se_vals, 2)
      upper95 <- round(f_vals + 1.96 * se_vals, 2)
      
      data.frame(
        Period = as.character((n + 1):(n + h)),
        Forecast = f_vals,
        Std_Error = se_vals,
        Lower_95 = lower95,
        Upper_95 = upper95
      )
    })
  })
}
