# R/ap_transportation.R
library(shiny)

ap_transportation_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("Aggregate Planning: Transportation Method"),
    sidebarLayout(
      sidebarPanel(
        ap_file_ui(ns),
        hr(),
        h4("Method Option"),
        radioButtons(ns("tp_method"), "Solution Shown in Detail",
                     choices = c("Optimal (Cheapest Cell First)" = "cheapest",
                                 "North-West Corner Starting Solution" = "nw_corner")),
        hr(),
        h4("Plant & Capacity Data"),
        numericInput(ns("init_workforce"), "Starting Workforce (W0)", value = 15, min = 0),
        numericInput(ns("workers"), "Constant Workforce During the Plan", value = 15, min = 0),
        numericInput(ns("max_ot_pct"), "Max Overtime (% of Regular)", value = 25, min = 0, max = 100),
        numericInput(ns("sub_cap_per_period"), "Subcontracting Capacity per Period", value = 500, min = 0),
        numericInput(ns("init_inv"), "Starting Inventory (I0)", value = 200, min = 0),
        numericInput(ns("final_inv"), "Ending Inventory Target (In)", value = 200, min = 0),
        hr(),
        ap_k_ui(ns),
        hr(),
        h4("Cost Parameters ($)"),
        numericInput(ns("c_hire"), "Hiring Cost ($/worker)", value = 500, min = 0),
        numericInput(ns("c_fire"), "Firing Cost ($/worker)", value = 800, min = 0),
        numericInput(ns("c_hold"), "Holding Cost ($/unit/period)", value = 4, min = 0),
        numericInput(ns("c_regular"), "Regular Time Cost ($/unit)", value = 20, min = 0),
        numericInput(ns("c_overtime"), "Overtime Cost ($/unit)", value = 30, min = 0),
        numericInput(ns("c_subcontract"), "Subcontracting Cost ($/unit)", value = 40, min = 0)
      ),
      mainPanel(
        uiOutput(ns("plan_editor")),
        hr(),
        h3(textOutput(ns("method_title"))),
        plotOutput(ns("cum_plot")),
        hr(),
        h4("Cost Comparison ($)"),
        div(style = "overflow-x: auto;", tableOutput(ns("cost_table"))),
        h4("Allocation Table (Units from Each Source to Each Demand Period)"),
        helpText("The last demand period includes the ending inventory target."),
        div(style = "max-height: 420px; overflow: auto;", tableOutput(ns("alloc_matrix"))),
        h4("Unit Costs (Production + Holding)"),
        div(style = "max-height: 420px; overflow: auto;", tableOutput(ns("unit_costs"))),
        h4("Plan Schedule"),
        div(style = "overflow-x: auto;", tableOutput(ns("plan_table_orig"))),
        conditionalPanel(
          condition = "output.has_rounded_plan == true", ns = ns,
          h4("Plan Schedule (Workers Rounded Up to Whole Numbers)"),
          div(style = "overflow-x: auto;", tableOutput(ns("plan_table_rounded")))
        )
      )
    )
  )
}

# Sources are the starting inventory plus regular time, overtime and subcontracting
# of each period. The columns are the demand periods and the unused capacity.
transport_tableau <- function(df, W, K, ot_ratio, sub_cap, I0, I_final, costs) {
  n <- nrow(df)
  regular <- W * K * df$WorkingDays
  supply <- c(I0, as.vector(rbind(regular, ot_ratio * regular, sub_cap)))
  made_in <- c(0, rep(1:n, each = 3))                         # 0 = starting inventory
  type <- c("Inventory", rep(c("Regular", "Overtime", "Subcontract"), n))
  base <- c(0, rep(c(costs$regular, costs$overtime, costs$subcontract), n))
  demand <- df$Demand
  demand[n] <- demand[n] + I_final
  
  # Supply of a period cannot cover earlier demand, so check capacity cumulatively
  available <- sapply(1:n, function(t) sum(supply[made_in <= t]))
  short <- which(cumsum(demand) > available + 1e-6)
  p45_check(length(short) == 0,
            paste0("Not enough capacity: cumulative demand up to ", df$Period[short[1]], " is ",
                   p45_fmt(cumsum(demand)[short[1]], 0), " units but only ", p45_fmt(available[short[1]], 0),
                   " units can be supplied. Increase the workforce, K, overtime or subcontracting."))
  
  # Unit cost = production cost + holding cost x periods in stock. Inf = not allowed.
  unit <- outer(seq_along(supply), 1:n, function(i, j) {
    ifelse(made_in[i] <= j, base[i] + costs$hold * (j - pmax(made_in[i], 1)), Inf)
  })
  list(supply = supply, demand = c(demand, sum(supply) - sum(demand)), unit = cbind(unit, 0),
       made_in = made_in, type = type,
       label = ifelse(made_in == 0, "Starting Inventory", paste(c("", df$Period)[made_in + 1], type)))
}

# Fill the cells in the given order. Each cell takes as much as possible.
fill_cells <- function(tab, cells) {
  x <- matrix(0, length(tab$supply), length(tab$demand))
  s <- tab$supply
  d <- tab$demand
  for (k in seq_len(nrow(cells))) {
    i <- cells[k, 1]
    j <- cells[k, 2]
    q <- min(s[i], d[j])
    if (q > 1e-9) {
      x[i, j] <- q
      s[i] <- s[i] - q
      d[j] <- d[j] - q
    }
  }
  x
}

# North-west corner: start at the top left, move right when a demand is
# complete and move down when a source is exhausted.
nw_corner <- function(tab) {
  x <- matrix(0, length(tab$supply), length(tab$demand))
  s <- tab$supply
  d <- tab$demand
  i <- 1
  j <- 1
  while (i <= length(s) && j <= length(d)) {
    q <- min(s[i], d[j])
    x[i, j] <- q
    s[i] <- s[i] - q
    d[j] <- d[j] - q
    if (s[i] <= 1e-9) i <- i + 1 else j <- j + 1
  }
  x
}

# Cheapest cell first. Without backorders this order is optimal for this table.
# Starting inventory is used first and unused capacity is filled last.
cheapest_cell <- function(tab) {
  n <- length(tab$demand) - 1
  cells <- which(is.finite(tab$unit), arr.ind = TRUE)
  rank <- order(cells[, 2] > n, cells[, 1] != 1, tab$unit[cells], cells[, 2], cells[, 1])
  fill_cells(tab, cells[rank, , drop = FALSE])
}

ap_transport_plan <- function(df, W, K, ot_ratio, sub_cap, W0, I0, I_final, costs, method = "cheapest") {
  tab <- transport_tableau(df, W, K, ot_ratio, sub_cap, I0, I_final, costs)
  x <- if (method == "nw_corner") nw_corner(tab) else cheapest_cell(tab)
  n <- nrow(df)
  used <- rowSums(x[, 1:n, drop = FALSE])                     # production used from each source
  plan <- ap_build_plan(df, W0, I0, rep(W, n), used[tab$type == "Regular"],
                        used[tab$type == "Overtime"], used[tab$type == "Subcontract"])
  list(plan = plan, alloc = x, tab = tab)
}

ap_transportation_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    plan_input <- ap_plan_server(input, output, session)
    
    solution <- reactive(show_errors({
      df <- plan_input()
      W <- p45_num(input$workers, "Constant workforce", positive = TRUE)
      W0 <- p45_num(input$init_workforce, "Starting workforce")
      I0 <- p45_num(input$init_inv, "Starting inventory")
      I_final <- p45_num(input$final_inv, "Ending inventory")
      costs <- ap_costs(input)
      solve <- function(W, method) {
        ap_transport_plan(df, W, ap_read_k(input), p45_num(input$max_ot_pct, "Maximum overtime") / 100,
                          p45_num(input$sub_cap_per_period, "Subcontracting capacity"), W0, I0, I_final, costs, method)
      }
      # Both methods are solved so that their costs can be compared
      original <- list(nw_corner = solve(W, "nw_corner"), cheapest = solve(W, "cheapest"))
      rounded <- if (ap_is_fractional(W)) {
        list(nw_corner = solve(ap_whole(W), "nw_corner"), cheapest = solve(ap_whole(W), "cheapest"))
      }
      list(original = original, rounded = rounded, I0 = I0, I_final = I_final, costs = costs, periods = df$Period)
    }))
    
    output$has_rounded_plan <- reactive(!is.null(solution()$rounded))
    outputOptions(output, "has_rounded_plan", suspendWhenHidden = FALSE)
    
    output$method_title <- renderText({
      if (input$tp_method == "cheapest") "Transportation Plan: Optimal (Cheapest Cell First)" else "Transportation Plan: North-West Corner Starting Solution"
    })
    
    output$cum_plot <- renderPlot({
      s <- solution()
      m <- input$tp_method
      plot_cumulative_plan(s$original[[m]]$plan, s$I0, s$I_final,
                           if (m == "cheapest") "Optimal" else "North-West Corner", s$rounded[[m]]$plan)
    })
    
    output$cost_table <- renderTable({
      s <- solution()
      plans <- list("North-West Corner" = s$original$nw_corner$plan, "Optimal" = s$original$cheapest$plan)
      if (!is.null(s$rounded)) {
        plans[["North-West Corner (Whole Workers)"]] <- s$rounded$nw_corner$plan
        plans[["Optimal (Whole Workers)"]] <- s$rounded$cheapest$plan
      }
      ap_cost_table(plans, s$costs)
    }, align = "r")
    
    # Shared layout of the allocation and unit cost tables
    source_table <- function(values, z, periods) {
      values <- as.data.frame(values)
      names(values) <- c(periods, "Unused Capacity")
      cbind(Source = z$tab$label, Capacity = p45_fmt(z$tab$supply, 1), values)
    }
    output$alloc_matrix <- renderTable({
      s <- solution()
      z <- s$original[[input$tp_method]]
      x <- z$alloc
      txt <- matrix(ifelse(x > 1e-9, p45_fmt(x, 1), ifelse(is.finite(z$tab$unit), "-", "x")), nrow(x))
      source_table(txt, z, s$periods)
    }, align = "r")
    output$unit_costs <- renderTable({
      s <- solution()
      z <- s$original$cheapest
      txt <- matrix(ifelse(is.finite(z$tab$unit), p45_fmt(z$tab$unit, 2), "x"), nrow(z$tab$unit))
      source_table(txt, z, s$periods)
    }, align = "r")
    
    output$plan_table_orig <- renderTable(ap_plan_table(solution()$original[[input$tp_method]]$plan), align = "r")
    output$plan_table_rounded <- renderTable({
      req(!is.null(solution()$rounded))
      ap_plan_table(solution()$rounded[[input$tp_method]]$plan)
    }, align = "r")
  })
}
