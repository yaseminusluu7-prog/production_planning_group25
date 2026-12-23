# R/ap_helpers.R
# Data input, cost calculation and plots shared by the Aggregate Planning menu.

# ---- Demand data: upload + editable table ------------------------------------

ap_default_plan <- function() {
  data.frame(
    Period = paste0("Period_", 1:6),
    Demand = c(1800, 1500, 2100, 2500, 1900, 2200),
    WorkingDays = c(22, 19, 21, 22, 20, 22)
  )
}

# Read an uploaded plan. Headings are matched without case, spaces or underscores.
# If no heading matches, the first three columns are used in order.
ap_read_plan <- function(file) {
  d <- p45_read_file(file)
  p45_check(ncol(d) >= 3, "The file needs three columns: Period, Demand and WorkingDays.")
  demand <- p45_column(d, c("Demand", "Forecast", "DemandForecast"), fallback = d[[2]])
  days <- p45_column(d, c("WorkingDays", "Days", "WorkDays"), fallback = d[[3]])
  period <- p45_column(d, c("Period", "PeriodName", "Month", "Quarter", "Week"), fallback = d[[1]])
  data.frame(Period = period, Demand = demand, WorkingDays = days)
}

ap_file_ui <- function(ns) {
  tagList(
    fileInput(ns("file"), "Upload Plan Data (.xlsx, .xls, .csv)", accept = c(".xlsx", ".xls", ".csv")),
    helpText("Columns: Period, Demand, WorkingDays. Sample data is used until a file is uploaded. Period names, demand and days can be edited in the table.")
  )
}

# Validated copy of the editable table
ap_check_plan <- function(d) {
  data.frame(
    Period = p45_names(d[[1]], "Period names"),
    Demand = p45_num(d[[2]], "Demand"),
    WorkingDays = p45_num(d[[3]], "Working days", positive = TRUE)
  )
}

# Returns the edited plan data and draws the editor in output$plan_editor
ap_plan_server <- function(input, output, session) {
  source_data <- reactive({
    if (is.null(input$file)) ap_default_plan() else show_errors(ap_read_plan(input$file))
  })
  output$plan_editor <- renderUI({
    div(class = "ap-editor", p45_grid(session$ns("plan_grid"), "Editable Period & Demand Data", source_data()))
  })
  # The table is needed even before the tab is opened for the first time
  outputOptions(output, "plan_editor", suspendWhenHidden = FALSE)
  reactive({
    req(input$plan_grid)
    show_errors(ap_check_plan(p45_read_grid(input$plan_grid)))
  })
}

# ---- Productivity and plant data --------------------------------------------

ap_k_ui <- function(ns) {
  tagList(
    h4("Productivity (K)"),
    radioButtons(ns("k_mode"), "Productivity Input Mode",
                 choices = c("Enter Directly (units/worker/day)" = "direct", "Compute from Past Data" = "compute")),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'direct'", ns("k_mode")),
      numericInput(ns("k_direct"), "K Value", value = 5, min = 0.01, step = 0.1)
    ),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'compute'", ns("k_mode")),
      numericInput(ns("past_units"), "Past Total Units Produced", value = 1500, min = 0),
      numericInput(ns("past_workers"), "Past Number of Workers", value = 15, min = 0),
      numericInput(ns("past_days"), "Past Working Days", value = 20, min = 0)
    )
  )
}

# K = units produced / (workers x working days)
calc_k_value <- function(k_mode, k_direct, past_units, past_workers, past_days) {
  if (k_mode == "direct") return(p45_num(k_direct, "K", positive = TRUE))
  p45_num(past_units, "Past units", positive = TRUE) /
    (p45_num(past_workers, "Past workers", positive = TRUE) * p45_num(past_days, "Past working days", positive = TRUE))
}

ap_read_k <- function(input) {
  calc_k_value(input$k_mode, input$k_direct, input$past_units, input$past_workers, input$past_days)
}

# Round workers up. Tiny solver noise such as 15.0000001 stays 15.
ap_whole <- function(w) ceiling(w - 1e-6)
ap_is_fractional <- function(w) any(abs(w - round(w)) > 1e-6)

# ---- Plan table and costs -----------------------------------------------------

# Net demand: starting inventory is deducted from the first period and the
# ending inventory target is added to the last period.
calc_net_demand <- function(demand, initial_inv, final_inv) {
  n <- length(demand)
  demand[1] <- demand[1] - initial_inv
  demand[n] <- demand[n] + final_inv
  demand
}

# Build the plan from workers and production. Values stay unrounded here, only
# the displayed table is rounded.
ap_build_plan <- function(df, W0, I0, workers, regular, overtime = 0, subcontract = 0, idle = NULL) {
  n <- nrow(df)
  change <- diff(c(W0, workers))
  change[abs(change) < 1e-9] <- 0
  production <- regular + overtime + subcontract
  inventory <- I0 + cumsum(production - df$Demand)
  inventory[abs(inventory) < 1e-6] <- 0
  plan <- data.frame(
    Period = df$Period, Demand = df$Demand, WorkingDays = df$WorkingDays,
    Workers = workers, Hired = pmax(change, 0), Fired = pmax(-change, 0),
    Regular_Prod = regular, Overtime_Prod = rep(overtime, length.out = n),
    Subcontract_Prod = rep(subcontract, length.out = n),
    Production = production, Ending_Inventory = inventory
  )
  if (!is.null(idle)) plan$Idle_Worker_Days <- idle
  plan
}

# Columns that are not used by the plan are left out of the table
ap_plan_table <- function(plan) {
  for (col in c("Overtime_Prod", "Subcontract_Prod", "Idle_Worker_Days")) {
    if (col %in% names(plan) && all(plan[[col]] < 1e-6)) plan[[col]] <- NULL
  }
  num <- sapply(plan, is.numeric)
  plan[num] <- lapply(plan[num], function(x) format(round(x, 2), trim = TRUE, drop0trailing = TRUE, scientific = FALSE))
  names(plan) <- gsub("_", " ", names(plan))
  plan
}

# costs: hire, fire, hold, regular, overtime, subcontract and optionally idle
calc_plan_costs <- function(plan, costs) {
  amount <- c(
    "Hiring Cost" = sum(plan$Hired) * costs$hire,
    "Firing Cost" = sum(plan$Fired) * costs$fire,
    "Holding Cost" = sum(plan$Ending_Inventory) * costs$hold,
    "Regular Time Cost" = sum(plan$Regular_Prod) * costs$regular,
    "Overtime Cost" = sum(plan$Overtime_Prod) * costs$overtime,
    "Subcontracting Cost" = sum(plan$Subcontract_Prod) * costs$subcontract
  )
  if (!is.null(costs$idle)) amount <- c(amount, "Idle Time Cost" = sum(plan$Idle_Worker_Days) * costs$idle)
  c(amount, "TOTAL COST" = sum(amount))
}

# One column per plan, so the whole-worker cost stands next to the original cost
ap_cost_table <- function(plans, costs) {
  values <- lapply(plans, calc_plan_costs, costs = costs)
  out <- data.frame(Cost_Component = names(values[[1]]))
  for (k in names(values)) out[[k]] <- format(round(unname(values[[k]]), 2), big.mark = ",", nsmall = 2, trim = TRUE)
  names(out)[1] <- "Cost Component"
  out
}

ap_costs <- function(input, idle = FALSE) {
  value <- function(id, label) p45_num(input[[id]], label)
  z <- list(hire = value("c_hire", "Hiring cost"), fire = value("c_fire", "Firing cost"),
            hold = value("c_hold", "Holding cost"), regular = value("c_regular", "Regular time cost"),
            overtime = value("c_overtime", "Overtime cost"), subcontract = value("c_subcontract", "Subcontracting cost"))
  if (idle) z$idle <- value("c_idle", "Idle time cost")
  z
}

# ---- Cumulative production vs cumulative net demand ----------------------------

plot_cumulative_plan <- function(plan, I0, I_final, title, rounded = NULL) {
  periods <- seq_len(nrow(plan))
  net <- cumsum(calc_net_demand(plan$Demand, I0, I_final))
  prod <- cumsum(plan$Production)
  round_prod <- if (!is.null(rounded)) cumsum(rounded$Production)
  all_vals <- c(0, net, prod, round_prod)
  plot(periods, net, type = "b", pch = 16, col = "#C53030", lwd = 2,
       xlab = "Period", ylab = "Cumulative Units", ylim = c(min(all_vals), max(all_vals) * 1.15),
       xaxt = "n", main = paste("Cumulative Production vs Cumulative Net Demand:", title))
  axis(1, at = periods, labels = plan$Period)
  grid(col = "lightgray", lty = "dotted")
  lines(periods, prod, type = "b", pch = 17, col = "#2B6CB0", lwd = 2, lty = 2)
  if (!is.null(rounded)) lines(periods, round_prod, type = "b", pch = 15, col = "#2F855A", lwd = 2, lty = 3)
  k <- if (is.null(rounded)) 1:2 else 1:3
  legend("topleft", legend = c("Cumulative Net Demand", "Cumulative Production", "Cumulative Production (Whole Workers)")[k],
         col = c("#C53030", "#2B6CB0", "#2F855A")[k], pch = c(16, 17, 15)[k], lty = (1:3)[k], lwd = 2, bty = "n")
}

# ---- Results area shared by the heuristic and LP pages --------------------------

ap_results_ui <- function(ns) {
  tagList(
    plotOutput(ns("cum_plot")),
    hr(),
    h4("Cost Breakdown ($)"),
    tableOutput(ns("cost_table")),
    h4("Plan Schedule (Original)"),
    div(style = "overflow-x: auto;", tableOutput(ns("plan_table_orig"))),
    conditionalPanel(
      condition = "output.has_rounded_plan == true", ns = ns,
      h4("Plan Schedule (Workers Rounded Up to Whole Numbers)"),
      div(style = "overflow-x: auto;", tableOutput(ns("plan_table_rounded")))
    ),
    conditionalPanel(
      condition = "output.has_rounded_plan == false", ns = ns,
      helpText("The number of workers is already whole in every period, so no rounded plan is needed.")
    )
  )
}

# solution() returns original, rounded (NULL if not needed), I0, I_final, costs and title
ap_render_results <- function(output, solution) {
  output$has_rounded_plan <- reactive(!is.null(solution()$rounded))
  outputOptions(output, "has_rounded_plan", suspendWhenHidden = FALSE)
  output$cum_plot <- renderPlot({
    s <- solution()
    plot_cumulative_plan(s$original, s$I0, s$I_final, s$title, s$rounded)
  })
  output$cost_table <- renderTable({
    s <- solution()
    plans <- list("Original Plan" = s$original)
    if (!is.null(s$rounded)) plans[["Whole Workers"]] <- s$rounded
    ap_cost_table(plans, s$costs)
  }, align = "r")
  output$plan_table_orig <- renderTable(ap_plan_table(solution()$original), align = "r")
  output$plan_table_rounded <- renderTable({
    req(!is.null(solution()$rounded))
    ap_plan_table(solution()$rounded)
  }, align = "r")
}
