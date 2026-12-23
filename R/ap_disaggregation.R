# R/ap_disaggregation.R
# Splits the aggregate plan among product families with the square-root rule.
library(shiny)

ap_disaggregation_ui <- function(id) {
  ns <- NS(id)
  plan <- data.frame(Period = paste0("Period_", 1:6), Production = c(1600, 1500, 2100, 2500, 1900, 2400))
  families <- data.frame(Family = c("Family_A", "Family_B", "Family_C"),
                         AnnualDemand = c(12000, 8000, 4000), SetupCost = c(100, 150, 50))
  p45_page(ns, "Disaggregation: square-root rule",
    "Split the aggregate production of each period among product families.",
    tagList(
      tags$h4("Aggregate plan"), p45_input_mode(ns, "plan_mode", "Editable table"),
      conditionalPanel("input.plan_mode == 'manual'", ns = ns,
                       p45_grid(ns("plan"), "Aggregate production by period", plan)),
      conditionalPanel("input.plan_mode == 'file'", ns = ns, p45_file(ns("plan_file")),
                       helpText("Required columns: Period and Production.")),
      tags$h4("Product families"), p45_input_mode(ns, "family_mode", "Editable table"),
      conditionalPanel("input.family_mode == 'manual'", ns = ns,
                       p45_grid(ns("families"), "Annual demand and setup cost", families)),
      conditionalPanel("input.family_mode == 'file'", ns = ns, p45_file(ns("family_file")),
                       helpText("Required columns: Family, AnnualDemand and SetupCost.")),
      radioButtons(ns("rule"), "Allocation rule",
                   choices = c("sqrt(setup cost x demand)" = "setup",
                               "sqrt(demand), equal setup costs" = "demand")),
      helpText("Copy the Production column of any plan table in the Aggregate Planning menu to split that plan.")
    ), "Aggregate planning")
}

# Whole units that still add up to the period total (largest remainder method)
round_to_total <- function(x, total) {
  base <- floor(x + 1e-9)
  extra <- round(total) - sum(base)
  if (extra > 0) {
    top <- order(base - x)[seq_len(extra)]
    base[top] <- base[top] + 1
  }
  base
}

# Minimizing sum(K[j] * D[j] / Y[j]) subject to sum(Y[j]) = X gives
# Y[j] = X * sqrt(K[j] * D[j]) / sum(sqrt(K * D)).
disaggregate_plan <- function(period, production, family, demand, setup, rule = "setup") {
  period <- p45_names(period, "Period names")
  production <- p45_num(production, "Aggregate production")
  family <- p45_names(family, "Family names")
  demand <- p45_num(demand, "Annual demand", positive = TRUE)
  setup <- p45_num(setup, "Setup cost", positive = TRUE)
  p45_check(sum(production) > 0, "Aggregate production must be positive in at least one period.")
  weight <- sqrt(if (rule == "setup") setup * demand else demand)
  share <- weight / sum(weight)
  units <- t(sapply(production, function(x) round_to_total(x * share, x)))
  units <- matrix(units, length(period), dimnames = list(period, family))
  
  # Annual setup cost when the average period quantity is used as the run size
  average <- mean(production[production > 0])
  setup_cost <- function(s) setup * demand / (average * s)
  list(
    shares = data.frame(Family = family, AnnualDemand = demand, SetupCost = setup, SqrtWeight = weight,
                        SharePct = 100 * share, AverageRun = average * share,
                        RunsPerYear = demand / (average * share), AnnualSetupCost = setup_cost(share)),
    units = units, cost = sum(setup_cost(share)), proportional_cost = sum(setup_cost(demand / sum(demand))))
}

ap_disaggregation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      if (identical(input$plan_mode, "file")) {
        d <- p45_read_file(input$plan_file)
        period <- p45_column(d, "Period")
        production <- p45_column(d, c("Production", "AggregateProduction", "Units"))
      } else {
        d <- p45_read_grid(input$plan)
        period <- d[[1]]
        production <- d[[2]]
      }
      if (identical(input$family_mode, "file")) {
        g <- p45_read_file(input$family_file)
        g <- list(p45_column(g, "Family"), p45_column(g, c("AnnualDemand", "Demand")), p45_column(g, "SetupCost"))
      } else {
        g <- p45_read_grid(input$families)
      }
      z <- disaggregate_plan(period, production, g[[1]], g[[2]], g[[3]], input$rule)
      s <- z$shares
      table <- data.frame(Period = rownames(z$units), z$units, Total = rowSums(z$units), check.names = FALSE, row.names = NULL)
      total <- table[1, ]
      total[] <- c(list("Total"), as.list(colSums(table[-1])))
      p45_result(
        paste0("Split each period as ", paste0(s$Family, " ", p45_fmt(s$SharePct, 1), "%", collapse = ", "),
               ". The annual setup cost is ", p45_money(z$cost), "."),
        c("Aggregate production" = p45_int(sum(z$units)), "Annual setup cost" = p45_money(z$cost),
          "Demand-proportional split" = p45_money(z$proportional_cost)),
        tagList(
          p45_table("Disaggregated plan (whole units)", rbind(table, total), 0,
                    note = "Units are rounded so that each row still adds up to the aggregate plan of the period."),
          p45_table("Square-root shares", s, 2,
                    note = "Share = square-root weight / sum of weights. Setup cost assumes one run of the average period quantity.")),
        function() {
          cols <- p45_colours(ncol(z$units))
          par(mar = c(4.5, 5, 2.7, 1.3))
          barplot(t(z$units), col = cols, border = NA, ylab = "Units", names.arg = rownames(z$units),
                  main = "Aggregate plan by product family", ylim = c(0, 1.25 * max(rowSums(z$units))))
          legend("top", legend = colnames(z$units), fill = cols, border = NA, bty = "n", horiz = ncol(z$units) <= 5, cex = 0.85)
        },
        table)
    }, "disaggregated_plan.csv")
  })
}
