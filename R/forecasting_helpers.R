# R/forecasting_helpers.R
# Shared data reader, error measures and output renderers of the Forecasting menu.
library(readxl)

# Convert a text column to numbers when every filled cell is numeric.
# Accepts both decimal points and decimal commas (Turkish Excel exports "10,5").
to_number_if_possible <- function(x) {
  txt <- trimws(as.character(x))
  txt[is.na(txt) | txt %in% c("", "NA")] <- NA
  num <- suppressWarnings(as.numeric(sub(",", ".", txt, fixed = TRUE)))
  if (all(is.na(txt)) || any(is.na(num) & !is.na(txt))) return(x)
  num
}

# Data reader helper (supports .xlsx/.xls and comma, semicolon or tab separated .csv)
read_uploaded_series <- function(file_path, file_name) {
  ext <- tolower(tools::file_ext(file_name))
  if (ext %in% c("xlsx", "xls")) {
    df <- as.data.frame(readxl::read_excel(file_path))
  } else if (ext == "csv") {
    # The separator is detected from the heading line
    header <- readLines(file_path, n = 1L, warn = FALSE)
    sep <- if (grepl(";", header, fixed = TRUE)) ";" else if (grepl("\t", header, fixed = TRUE)) "\t" else ","
    df <- read.csv(file_path, sep = sep, colClasses = "character", fileEncoding = "UTF-8-BOM")
  } else {
    stop("Unsupported file format. Please upload .xlsx, .xls, or .csv", call. = FALSE)
  }
  for (j in seq_along(df)) {
    if (is.character(df[[j]])) df[[j]] <- to_number_if_possible(df[[j]])
  }
  df
}

# Sample data shown until the user uploads a file (16 quarters, three series)
sample_forecast_data <- function() {
  data.frame(
    Period = 1:16,
    Stationary = c(200, 250, 175, 186, 225, 285, 305, 190, 210, 238, 221, 249, 204, 231, 262, 217),
    Trend = c(112, 121, 126, 139, 143, 155, 158, 171, 175, 188, 191, 204, 206, 219, 226, 233),
    Seasonal = c(72, 107, 55, 88, 83, 121, 66, 101, 94, 136, 75, 113, 106, 149, 84, 126)
  )
}

# Clean numeric series. Blank rows at the end are dropped, gaps inside are reported.
clean_series <- function(x, min_length = 3) {
  y <- suppressWarnings(as.numeric(x))
  filled <- which(!is.na(y))
  if (length(filled) == 0) stop("The selected column has no numeric values. Choose another series.", call. = FALSE)
  y <- y[seq_len(max(filled))]
  if (anyNA(y)) {
    stop(paste("The series has missing or non-numeric values in row(s)", paste(which(is.na(y)), collapse = ", ")), call. = FALSE)
  }
  if (length(y) < min_length) stop(paste("The series needs at least", min_length, "periods."), call. = FALSE)
  y
}

# Unrounded error measures. The error is e = F - D (forecast minus demand).
error_values <- function(actual, forecast) {
  ok <- which(!is.na(actual) & !is.na(forecast))
  if (length(ok) == 0) return(c(MAD = NA_real_, MSE = NA_real_, MAPE = NA_real_))
  e <- forecast[ok] - actual[ok]
  nz <- actual[ok] != 0 # MAPE is undefined for zero demand, those periods are skipped
  c(MAD = mean(abs(e)),
    MSE = mean(e^2),
    MAPE = if (any(nz)) 100 * mean(abs(e[nz] / actual[ok][nz])) else NA_real_)
}

# Error table shown in every forecasting module
calc_error_measures <- function(actual, forecast) {
  actual <- as.numeric(actual)
  forecast <- as.numeric(forecast)
  ok <- which(!is.na(actual) & !is.na(forecast))
  data.frame(
    Measure = c("MAD", "MSE", "MAPE (%)"),
    Value = round(unname(error_values(actual, forecast)), 3),
    Periods_Evaluated = if (length(ok) > 0) paste0(min(ok), "-", max(ok)) else "-"
  )
}

# Initial Level and Trend Estimator via Simple Linear Regression
# fit y = b0 + b1 * t on the first p periods. The level belongs to period 0.
calc_initial_level_trend <- function(series, p = 4) {
  p_eff <- min(length(series), max(2, p))
  t <- 1:p_eff
  y <- series[1:p_eff]
  fit <- lm(y ~ t)
  list(level = unname(coef(fit)[1]), slope = unname(coef(fit)[2]))
}

# Run a calculation and show its error message in the page instead of a crash
show_errors <- function(expr) {
  tryCatch(expr, shiny.silent.error = function(e) stop(e),
           error = function(e) validate(need(FALSE, conditionMessage(e))))
}

# Data loading shared by the three forecasting pages
forecast_data_server <- function(input, session, min_length = 3) {
  raw_data <- reactive({
    if (is.null(input$file)) return(sample_forecast_data())
    show_errors(read_uploaded_series(input$file$datapath, input$file$name))
  })
  observeEvent(raw_data(), {
    df <- raw_data()
    num_cols <- names(df)[sapply(df, is.numeric)]
    choices <- if (length(num_cols) > 0) num_cols else names(df)
    # A period counter is numeric too, so prefer the first other column
    first <- setdiff(choices, grep("^(period|month|week|quarter|year|t|no)$", choices, ignore.case = TRUE, value = TRUE))
    updateSelectInput(session, "col", choices = choices, selected = c(first, choices)[1])
  })
  reactive({
    req(input$col)
    df <- raw_data()
    req(input$col %in% names(df))
    show_errors(clean_series(df[[input$col]], min_length))
  })
}

# Summary, plot, error table, forecast table and seasonal factors.
# results() returns actual, forecast, future, param_info and optionally factors.
render_forecast_outputs <- function(output, results) {
  output$forecast_summary <- renderText({
    res <- results()
    paste0(res$param_info, " | Next Period Forecast: ", round(res$future[1], 2))
  })

  output$plot <- renderPlot({
    res <- results()
    y <- res$actual
    f <- res$forecast
    n <- length(y)
    h <- length(res$future)
    plot(1:n, y, type = "b", pch = 16, col = "grey30", lwd = 2,
         xlab = "Period", ylab = "Demand", xlim = c(1, n + h),
         ylim = extendrange(c(y, f, res$future), f = 0.12),
         main = paste("Actual vs Forecast -", res$param_info), cex.main = 1)
    lines(1:n, f, type = "b", pch = 17, col = "#2B6CB0", lty = 2, lwd = 2)
    lines(n + 1:h, res$future, type = "b", pch = 18, col = "#C53030", cex = 1.6)
    legend("topleft", legend = c("Actual Demand", "Forecast", "Future Forecast"),
           col = c("grey30", "#2B6CB0", "#C53030"), pch = c(16, 17, 18), lty = c(1, 2, 1),
           horiz = TRUE, bty = "n")
  })

  output$error_table <- renderTable({
    res <- results()
    calc_error_measures(res$actual, res$forecast)
  })

  output$forecast_table <- renderTable({
    res <- results()
    n <- length(res$actual)
    h <- length(res$future)
    data.frame(
      Period = as.character(1:(n + h)),
      Demand = c(res$actual, rep(NA, h)),
      Forecast = c(res$forecast, res$future),
      Error = c(res$forecast - res$actual, rep(NA, h)),
      check.names = FALSE
    )
  }, na = "-")

  output$factor_table <- renderTable({
    res <- results()
    req(!is.null(res$factors))
    data.frame(Season = as.character(seq_along(res$factors)), Factor = res$factors)
  }, digits = 4)
}

# Main panel shared by the stationary and the trend/seasonal pages
forecast_main_panel <- function(ns) {
  mainPanel(
    h3(textOutput(ns("forecast_summary"))),
    plotOutput(ns("plot")),
    hr(),
    fluidRow(
      column(5,
             h4("Error Measures"),
             tableOutput(ns("error_table")),
             uiOutput(ns("factor_box"))
      ),
      column(7,
             h4("Forecasts by Period (Error = Forecast - Demand)"),
             div(style = "max-height: 350px; overflow-y: auto;", tableOutput(ns("forecast_table")))
      )
    )
  )
}
