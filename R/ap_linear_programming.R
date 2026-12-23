# R/ap_linear_programming.R
library(shiny)

ap_lp_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("Aggregate Planning: Linear Programming (LP)"),
    sidebarLayout(
      sidebarPanel(
        ap_file_ui(ns),
        hr(),
        h4("LP Model Capabilities & Options"),
        checkboxInput(ns("opt_overtime"), "Allow Overtime Production", value = TRUE),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("opt_overtime")),
          numericInput(ns("max_ot_pct"), "Max Overtime (% of Regular Time)", value = 25, min = 0, max = 100)
        ),
        checkboxInput(ns("opt_idle"), "Allow Idle Time (Under-utilization)", value = TRUE),
        checkboxInput(ns("opt_subcontract"), "Allow Subcontracting", value = TRUE),
        conditionalPanel(
          condition = sprintf("input['%s'] == true", ns("opt_subcontract")),
          numericInput(ns("max_sub_per_period"), "Max Subcontract Units / Period", value = 1000, min = 0)
        ),
        hr(),
        h4("Plant & Initial Data"),
        numericInput(ns("init_workforce"), "Starting Workforce (W0)", value = 15, min = 0),
        numericInput(ns("init_inv"), "Starting Inventory (I0)", value = 200, min = 0),
        numericInput(ns("final_inv"), "Ending Inventory Target (In)", value = 200, min = 0),
        hr(),
        ap_k_ui(ns),
        hr(),
        h4("Unit Costs ($)"),
        numericInput(ns("c_hire"), "Hiring ($/worker)", value = 500, min = 0),
        numericInput(ns("c_fire"), "Firing ($/worker)", value = 800, min = 0),
        numericInput(ns("c_hold"), "Holding ($/unit/period)", value = 4, min = 0),
        numericInput(ns("c_regular"), "Regular Time ($/unit)", value = 20, min = 0),
        numericInput(ns("c_overtime"), "Overtime ($/unit)", value = 30, min = 0),
        numericInput(ns("c_subcontract"), "Subcontracting ($/unit)", value = 40, min = 0),
        numericInput(ns("c_idle"), "Idle Time ($/worker/day)", value = 10, min = 0)
      ),
      mainPanel(
        uiOutput(ns("plan_editor")),
        hr(),
        h3("Optimal LP Aggregate Production Plan"),
        helpText("The whole-worker plan rounds the optimal workforce up, fixes it and solves the LP again for production, overtime, subcontracting and inventory."),
        ap_results_ui(ns)
      )
    )
  )
}

# LP model. Decision variables for each period t:
#   W workers, H hired, F fired, I ending inventory,
#   P regular, O overtime, S subcontracted production, U idle worker-days.
# fixed_w fixes the workforce (used for the whole-worker plan).
ap_solve_lp <- function(df, K, W0, I0, I_final, costs, ot_pct, max_sub, allow_idle = TRUE, fixed_w = NULL) {
  n <- nrow(df)
  vars <- c("W", "H", "F", "I", "P", "O", "S", "U")
  pos <- function(v, t) (t - 1) * length(vars) + match(v, vars)   # column number of variable v in period t
  
  obj <- rep(c(0, costs$hire, costs$fire, costs$hold, costs$regular, costs$overtime, costs$subcontract, costs$idle), n)
  rows <- list()
  dirs <- character()
  rhs <- numeric()
  # Add one constraint. coefs is a list of c(column, coefficient) pairs.
  add <- function(coefs, dir, value) {
    r <- numeric(length(obj))
    for (p in coefs) r[p[1]] <- p[2]
    rows[[length(rows) + 1]] <<- r
    dirs <<- c(dirs, dir)
    rhs <<- c(rhs, value)
  }
  
  for (t in 1:n) {
    cap <- K * df$WorkingDays[t]        # regular-time units per worker in period t
    # 1. Workforce balance: W[t] - W[t-1] - H[t] + F[t] = 0
    add(c(list(c(pos("W", t), 1), c(pos("H", t), -1), c(pos("F", t), 1)),
          if (t > 1) list(c(pos("W", t - 1), -1))), "=", if (t == 1) W0 else 0)
    # 2. Regular time: P[t] + K * U[t] = K * days[t] * W[t]
    add(list(c(pos("P", t), 1), c(pos("U", t), K), c(pos("W", t), -cap)), "=", 0)
    # 3. Inventory balance: I[t-1] + P[t] + O[t] + S[t] - I[t] = demand[t]
    add(c(list(c(pos("P", t), 1), c(pos("O", t), 1), c(pos("S", t), 1), c(pos("I", t), -1)),
          if (t > 1) list(c(pos("I", t - 1), 1))), "=", df$Demand[t] - if (t == 1) I0 else 0)
    # 4. Overtime limit as a share of regular capacity
    add(list(c(pos("O", t), 1), c(pos("W", t), -ot_pct * cap)), "<=", 0)
    # 5. Subcontracting limit
    add(list(c(pos("S", t), 1)), "<=", max_sub)
    # 6. Idle time is not allowed when the option is off
    if (!allow_idle) add(list(c(pos("U", t), 1)), "=", 0)
    if (!is.null(fixed_w)) add(list(c(pos("W", t), 1)), "=", fixed_w[t])
  }
  # 7. Ending inventory target
  add(list(c(pos("I", n), 1)), ">=", I_final)
  
  res <- lpSolve::lp("min", obj, do.call(rbind, rows), dirs, rhs)
  p45_check(res$status == 0, "The LP has no feasible plan with these limits.")
  x <- matrix(res$solution, nrow = n, byrow = TRUE, dimnames = list(NULL, vars))
  plan <- ap_build_plan(df, W0, I0, x[, "W"], x[, "P"], x[, "O"], x[, "S"], x[, "U"])
  list(plan = plan, objective = res$objval)
}

ap_lp_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    plan_input <- ap_plan_server(input, output, session)
    
    solution <- reactive(show_errors({
      df <- plan_input()
      W0 <- p45_num(input$init_workforce, "Starting workforce")
      I0 <- p45_num(input$init_inv, "Starting inventory")
      I_final <- p45_num(input$final_inv, "Ending inventory")
      costs <- ap_costs(input, idle = TRUE)
      # A closed option gets a capacity of zero
      ot_pct <- if (input$opt_overtime) p45_num(input$max_ot_pct, "Maximum overtime") / 100 else 0
      max_sub <- if (input$opt_subcontract) p45_num(input$max_sub_per_period, "Maximum subcontracting") else 0
      solve <- function(fixed_w = NULL) {
        ap_solve_lp(df, ap_read_k(input), W0, I0, I_final, costs, ot_pct, max_sub, input$opt_idle, fixed_w)$plan
      }
      original <- solve()
      list(original = original,
           rounded = if (ap_is_fractional(original$Workers)) solve(ap_whole(original$Workers)),
           I0 = I0, I_final = I_final, costs = costs, title = "Optimal LP")
    }))
    ap_render_results(output, solution)
  })
}
