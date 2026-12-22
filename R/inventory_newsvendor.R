# Assignment 5: single-period inventory
newsvendor_ui <- function(id) {
  ns <- NS(id)
  d <- data.frame(Demand = c(60, 80, 100, 120, 140), Probability = c(.1, .2, .4, .2, .1))
  manual <- tagList(
    p45_duo(numericInput(ns("cost"), "Unit cost ($)", 12, min = 0),
            numericInput(ns("sell"), "Selling price ($)", 20, min = 0)),
    p45_duo(numericInput(ns("salvage"), "Salvage value ($)", 5, min = 0),
            numericInput(ns("penalty"), "Lost sale penalty ($)", 0, min = 0)),
    numericInput(ns("start"), "Starting inventory (units)", 15, min = 0, step = 1))
  p45_page(ns, "Single period (Newsvendor)", "Set one stocking target before demand is known and deduct inventory already on hand.",
    tagList(
      p45_item_ui(ns, manual, "Use newsvendor_items.csv. Normal demand uses Mean and SD from the selected row."),
      tags$h4("Demand for the selling period"),
      radioButtons(ns("distribution"), NULL, choices = c("Normal" = "normal", "Discrete" = "discrete"), inline = TRUE),
      conditionalPanel("input.distribution == 'normal' && input.mode == 'manual'", ns = ns,
        p45_duo(numericInput(ns("mu"), "Mean demand", 100, min = 0),
                numericInput(ns("sd"), "Standard deviation", 20, min = 0))),
      conditionalPanel("input.distribution == 'discrete'", ns = ns,
        p45_input_mode(ns, "prob_mode", "Editable table"),
        conditionalPanel("input.prob_mode == 'manual'", ns = ns, p45_grid(ns("dist"), "Discrete demand", d)),
        conditionalPanel("input.prob_mode == 'file'", ns = ns, p45_file(ns("probs"), "Demand distribution"),
                         helpText("Use Demand and Probability. Optional ItemCode selects matching rows.")),
        helpText("Enter probabilities between 0 and 1 with a total of 1.")),
      helpText("All amounts refer to one selling period. Starting units cannot be returned before the sale.")
    ), "Inventory planning")
}

p45_news_plot <- function(z) {
  p <- z$policy
  stock <- sort(unique(c(seq(0, z$extent, length.out = 240), z$dist$Demand, p$Available, p$Target)))
  loss <- z$loss(stock)
  plot(stock, loss, type = "l", lwd = 2.5, col = p45_teal, xlab = "Units available before sales",
       ylab = "Expected loss ($)", main = "Expected overage and underage cost")
  abline(v = p$Target, col = p45_blue, lty = 2)
  points(p$Available, p$ExpectedLoss, col = p45_amber, pch = 19, cex = 1.4)
  legend("topright", c("Rounded target", "Actual stock"), lty = c(2, NA), pch = c(NA, 19),
         col = c(p45_blue, p45_amber), bty = "n", cex = .8)
}

newsvendor_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    read_item <- p45_item_reader(input, session)
    p45_report(output, session, function() {
      item <- read_item()
      value <- function(key, manual, fallback = NULL) {
        if (is.null(item)) manual else p45_column(item, key, fallback = fallback)
      }
      args <- list(item = value("ItemCode", input$code), cost = value("UnitCost", input$cost),
                   sell = value("SellingPrice", input$sell), salvage = value(c("SalvageValue", "Salvage"), input$salvage),
                   penalty = value("Penalty", input$penalty, 0), initial = value("StartingInventory", input$start, 0))
      if (identical(input$distribution, "discrete")) {
        if (identical(input$prob_mode, "file")) {
          d <- p45_read_file(input$probs)
          if ("itemcode" %in% names(d)) d <- d[d$itemcode %in% args$item, , drop = FALSE]
          p45_check(nrow(d) > 0, "The demand file has no rows for the selected item.")
          args$demand <- p45_column(d, "Demand")
          args$prob <- p45_column(d, c("Probability", "Prob"))
        } else {
          d <- p45_read_grid(input$dist)
          args$demand <- d[[1]]
          args$prob <- d[[2]]
        }
      } else {
        args$mu <- value("Mean", input$mu)
        args$sigma <- value(c("SD", "StdDev"), input$sd)
      }
      z <- do.call(p45_news, args)
      p <- z$policy
      advice <- if (p$OrderQty > 0) {
        paste0(p$ItemCode, ": order ", p45_int(p$OrderQty), " units before the selling period to reach ",
               p45_int(p$Target), " units")
      } else {
        paste0(p$ItemCode, ": order no additional units because current inventory already covers the target of ",
               p45_int(p$Target))
      }
      advice <- paste0(advice, ", with expected mismatch cost of ", p45_money(p$ExpectedLoss), ".")
      demand_table <- if (!is.null(z$dist)) {
        p45_table("Demand distribution", z$dist, 5,
          marked = seq_len(nrow(z$dist)) == which(z$dist$Cumulative >= p$CriticalRatio - 1e-12)[1],
          note = "Use the first demand whose cumulative probability reaches the critical ratio.")
      } else {
        p45_table("Normal demand", data.frame(Mean = as.numeric(p45_num(args$mu, "Mean")),
                  StandardDeviation = p45_num(args$sigma, "SD")), 4,
                  note = "Negative normal demand is treated as zero for stock and expected cost.")
      }
      p45_result(advice,
        c("Order now" = p45_int(p$OrderQty), "Target stock" = p45_int(p$Target),
          "Critical ratio" = paste0(p45_fmt(p$CriticalRatio * 100), "%")),
        tagList(
          p45_table("Critical ratio and optimal quantity",
            data.frame(OverageCo = p$Co, UnderageCu = p$Cu, CriticalRatio = p$CriticalRatio,
                       OptimalQ = p$ContinuousOrDiscreteQ, Target = p$Target), 5,
            note = "Co = cost minus salvage. Cu = price minus cost plus penalty. Critical ratio = Cu / (Cu + Co)."),
          p45_table("Rounded policy", p[, c("StartingInventory", "OrderQty", "Available", "PurchaseNow")]),
          p45_table("Expected results for this period", p[, c("ExpectedLeftover", "ExpectedShortage", "ExpectedLoss", "ExpectedProfit")],
                    3, note = "Loss = Co x expected leftover + Cu x expected shortage. Profit values all starting stock at unit cost."),
          demand_table),
        function() p45_news_plot(z), p)
    }, "newsvendor_policy.csv")
  })
}
