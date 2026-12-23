# R/ap_heuristic.R
library(shiny)

ap_heuristic_ui <- function(id) {
  ns <- NS(id)
  fluidPage(
    titlePanel("Aggregate Planning: Heuristic Plans"),
    sidebarLayout(
      sidebarPanel(
        ap_file_ui(ns),
        hr(),
        h4("Plan Selection"),
        selectInput(ns("plan_type"), "Select Strategy",
                    choices = c("Zero-Inventory (Chase) Plan" = "chase",
                                "Constant-Workforce (Level) Plan" = "level",
                                "Mixed Plan (Custom Workforce Change Periods)" = "mixed")),
        conditionalPanel(
          condition = sprintf("input['%s'] == 'mixed'", ns("plan_type")),
          textInput(ns("mixed_change_periods"), "Period numbers in which the workforce changes (comma-separated)", value = "1, 3, 5")
        ),
        hr(),
        h4("Plant & Initial Data"),
        numericInput(ns("init_workforce"), "Starting Workforce (W0)", value = 15, min = 0),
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
        helpText("The heuristic plans use regular time only. Overtime and subcontracting are available in the LP and transportation pages.")
      ),
      mainPanel(
        uiOutput(ns("plan_editor")),
        hr(),
        h3(textOutput(ns("plan_title"))),
        ap_results_ui(ns)
      )
    )
  )
}

# Zero-inventory (chase): each period produces exactly its own net demand.
# With whole workers the small surplus is carried to the next period.
chase_workers <- function(df, K, I0, I_final, whole = FALSE) {
  n <- nrow(df)
  per_worker <- K * df$WorkingDays
  need <- df$Demand
  need[n] <- need[n] + I_final
  workers <- numeric(n)
  inv <- I0
  for (t in 1:n) {
    w <- max(0, need[t] - inv) / per_worker[t]
    workers[t] <- if (whole) ap_whole(w) else w
    inv <- inv + workers[t] * per_worker[t] - need[t]
  }
  workers
}

# Constant workforce inside each segment. The level is the largest ratio of
# cumulative net demand to cumulative units per worker, so no period runs short.
segment_workers <- function(df, K, I0, I_final, starts, whole = FALSE) {
  n <- nrow(df)
  per_worker <- K * df$WorkingDays
  need <- df$Demand
  need[n] <- need[n] + I_final
  ends <- c(starts[-1] - 1, n)
  workers <- numeric(n)
  inv <- I0
  for (s in seq_along(starts)) {
    idx <- starts[s]:ends[s]
    w <- max(0, (cumsum(need[idx]) - inv) / cumsum(per_worker[idx]))
    if (whole) w <- ap_whole(w)
    workers[idx] <- w
    inv <- inv + sum(w * per_worker[idx] - need[idx])   # carried into the next segment
  }
  workers
}

ap_heuristic_plan <- function(df, K, W0, I0, I_final, type, changes = 1, whole = FALSE) {
  workers <- switch(type,
    chase = chase_workers(df, K, I0, I_final, whole),
    level = segment_workers(df, K, I0, I_final, 1, whole),
    mixed = segment_workers(df, K, I0, I_final, sort(unique(c(1, changes))), whole))
  ap_build_plan(df, W0, I0, workers, regular = workers * K * df$WorkingDays)
}

ap_heuristic_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    plan_input <- ap_plan_server(input, output, session)
    
    # Periods in which the workforce may change (mixed plan)
    change_periods <- reactive({
      n <- nrow(plan_input())
      txt <- trimws(unlist(strsplit(input$mixed_change_periods, ",")))
      x <- p45_num(txt[nzchar(txt)], "Workforce change periods", positive = TRUE, whole = TRUE)
      p45_check(all(x <= n), paste("Workforce change periods must be between 1 and", n))
      x
    })
    
    solution <- reactive(show_errors({
      df <- plan_input()
      W0 <- p45_num(input$init_workforce, "Starting workforce")
      I0 <- p45_num(input$init_inv, "Starting inventory")
      I_final <- p45_num(input$final_inv, "Ending inventory")
      changes <- if (input$plan_type == "mixed") change_periods() else 1
      solve <- function(whole) ap_heuristic_plan(df, ap_read_k(input), W0, I0, I_final, input$plan_type, changes, whole)
      original <- solve(FALSE)
      costs <- list(hire = p45_num(input$c_hire, "Hiring cost"), fire = p45_num(input$c_fire, "Firing cost"),
                    hold = p45_num(input$c_hold, "Holding cost"), regular = p45_num(input$c_regular, "Regular time cost"),
                    overtime = 0, subcontract = 0)
      list(original = original, rounded = if (ap_is_fractional(original$Workers)) solve(TRUE),
           I0 = I0, I_final = I_final, costs = costs,
           title = switch(input$plan_type, chase = "Chase Plan", level = "Level Plan", mixed = "Mixed Plan"))
    }))
    
    output$plan_title <- renderText({
      name <- switch(input$plan_type, chase = "Chase (Zero-Inventory) Strategy",
                     level = "Level (Constant-Workforce) Strategy", mixed = "Mixed Aggregate Plan")
      paste0("Aggregate Strategy: ", name, " (K = ", round(show_errors(ap_read_k(input)), 4), ")")
    })
    ap_render_results(output, solution)
  })
}
