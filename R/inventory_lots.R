# Common item controls for purchased lots, production runs and quantity discounts.
p45_lot_ui <- function(id, model) {
  ns <- NS(id)
  make <- model == "EPQ"
  discount <- model == "Discount"
  titles <- c(EOQ = "EOQ and reorder point", EPQ = "Production lot size",
              Discount = "All-units quantity discount")
  subtitles <- c(EOQ = "Decide how much to buy and when to reorder, even with several orders in transit.",
                 EPQ = "Plan the production run, the downtime and the maximum inventory.",
                 Discount = "Compare feasible whole-unit orders across all price ranges.")
  controls <- tagList(
    p45_duo(numericInput(ns("demand"), "Demand (units)", 12000, min = 0),
            p45_units_ui(ns, "du", "Demand per", "year")),
    if (make) p45_duo(numericInput(ns("production"), "Output (units)", 100, min = 0),
                      p45_units_ui(ns, "pu", "Output per", "day")),
    numericInput(ns("setup"), if (make) "Setup cost per run ($)" else "Cost per order ($)", 75, min = 0),
    if (!discount) numericInput(ns("price"), "Unit cost ($)", 20, min = 0),
    radioButtons(ns("holding"), "Annual holding cost", c("Direct h" = "direct", "I x c" = "rate"),
                 selected = if (discount) "rate" else "direct", inline = TRUE),
    conditionalPanel("input.holding == 'direct'", ns = ns,
                     numericInput(ns("h"), "Holding cost per unit per year ($)", 4, min = 0)),
    conditionalPanel("input.holding == 'rate'", ns = ns,
                     numericInput(ns("interest"), "Annual interest rate (%)", 20, min = 0)),
    p45_duo(numericInput(ns("lead"), if (make) "Setup lead time" else "Lead time", if (make) 2 else 35, min = 0),
            p45_units_ui(ns, "lu", "Lead time unit", "day")),
    p45_duo(numericInput(ns("days"), "Working days / year", 250, min = 1, max = 366, step = 1),
            numericInput(ns("ss"), "Safety stock", 0, min = 0)),
    helpText("One year = 12 months = 52 weeks. Daily rates use the working days above. Safety stock is optional.")
  )
  tiers <- data.frame(MinQty = c(1, 500, 1000, 2000), UnitCost = c(20, 19.5, 19.1, 18.9))
  hint <- paste0("Use the ", p45_lower(model), "_items.csv template. Use HoldingCost or InterestRate (%) per item.")
  p45_page(ns, titles[[model]], subtitles[[model]],
    tagList(p45_item_ui(ns, controls, hint),
      if (discount) tagList(
        tags$h4("All-units prices"), p45_input_mode(ns, "price_mode", "Editable table"),
        conditionalPanel("input.price_mode == 'manual'", ns = ns,
                         p45_grid(ns("tiers"), "Minimum quantity and unit cost ($)", tiers)),
        conditionalPanel("input.price_mode == 'file'", ns = ns, p45_file(ns("prices"), "Price ranges"),
                         helpText("Use MinQty and UnitCost. Optional ItemCode selects matching rows.")),
        helpText("Enter increasing minimum quantities and decreasing prices. The last range has no upper limit."))
    ), "Inventory planning")
}

p45_lot_data <- function(input, row, make, discount, base_price = NULL) {
  if (is.null(row)) {
    rate <- identical(input$holding, "rate")
    return(p45_item(input$code, input$demand, input$du, input$setup,
                    if (discount) base_price else input$price,
                    if (rate) input$interest else input$h, rate, input$lead, input$lu, input$days, input$ss,
                    if (make) input$production, if (make) input$pu else "year"))
  }
  field <- function(key, fallback = NULL) p45_column(row, key, fallback = fallback)
  nonempty <- function(x) !is.na(x) && nzchar(trimws(x))
  h <- field(c("HoldingCost", "h"), "")
  interest <- field(c("InterestRate", "RatePct"), "")
  p45_check(xor(nonempty(h), nonempty(interest)), "Provide exactly one of HoldingCost or InterestRate (%) for this item.")
  rate <- nonempty(interest)
  demand <- field(c("Demand", "AnnualDemand"))
  unit <- if ("demand" %in% names(row)) p45_lower(field("DemandUnit", "year")) else "year"
  p45_item(row$itemcode, demand, unit, field(c("OrderingCost", "SetupCost", "OrderCost")),
           if (discount) base_price else field("UnitCost"), if (rate) interest else h, rate,
           field("LeadTime"), p45_lower(field("LeadUnit", "day")), field("WorkingDays", 250),
           field("SafetyStock", 0), if (make) field("ProductionRate"),
           if (make) p45_lower(field("ProductionUnit", "year")) else "year")
}

p45_tiers <- function(input, code) {
  if (identical(input$price_mode, "file")) {
    d <- p45_read_file(input$prices)
    if ("itemcode" %in% names(d)) d <- d[d$itemcode %in% code, , drop = FALSE]
    p45_check(nrow(d) > 0, "The price file has no tiers for this item.")
    list(lower = p45_column(d, "MinQty"), prices = p45_column(d, c("UnitCost", "Price")))
  } else {
    d <- p45_read_grid(input$tiers)
    list(lower = d[[1]], prices = d[[2]])
  }
}

p45_stock_plot <- function(p, make) {
  t <- p$CycleDays
  base <- p$SafetyStock
  peak <- p$MaxInventory
  plot(NA_real_, xlim = c(0, 4 * t), ylim = c(0, 1.2 * peak), xaxs = "i", yaxs = "i",
       xlab = "Working days", ylab = "Units on hand", main = "Inventory over four replenishment cycles")
  grid(col = "#E3EAF0")
  for (i in 0:3) {
    start <- i * t
    if (make) {
      lines(start + c(0, p$UptimeDays, t), c(base, peak, base), col = p45_teal, lwd = 2.5)
    } else {
      lines(start + c(0, t, t), c(peak, base, peak), col = p45_teal, lwd = 2.5)
    }
  }
  if (base > 0) abline(h = base, col = p45_amber, lty = 3, lwd = 1.5)
  if (!make) {
    abline(h = p$ResidualTrigger, col = p45_blue, lty = 2, lwd = 1.5)
    label <- paste("On-hand trigger =", p45_int(p$ResidualTrigger))
  } else {
    abline(v = (0:3) * t + p$UptimeDays, col = p45_blue, lty = 2)
    label <- "End of production"
  }
  legend("topright", label, lty = 2, col = p45_blue, bty = "n", cex = .82)
}

p45_price_plot <- function(x, z) {
  d <- z$tiers
  qmax <- max(10, d$MinQty * 1.25, d$Candidate * 1.6, d$EOQ * 1.3)
  qmin <- max(1, min(d$Candidate, d$EOQ) / 5)
  qmin <- min(qmin, max(1, d$Candidate[1] / 4))
  q <- sort(unique(c(seq(qmin, qmax, length.out = 650), d$Candidate,
                     d$MinQty[d$MinQty >= qmin], d$MaxQty[is.finite(d$MaxQty) & d$MaxQty >= qmin])))
  cols <- p45_colours(nrow(d))
  cost <- vapply(d$UnitCost, function(price) p45_cost(x, q, price)$Total, numeric(length(q)))
  plot(NA_real_, xlim = range(q), ylim = extendrange(cost, f = .07),
       xlab = "Order quantity (units)", ylab = "Annual cost ($)", main = "All-units cost curves")
  grid(col = "#E3EAF0")
  for (i in seq_len(nrow(d))) {
    lines(q, cost[, i], col = adjustcolor(cols[i], alpha.f = .55), lty = 3)
    ok <- q >= d$MinQty[i] & q <= d$MaxQty[i]
    lines(q[ok], cost[ok, i], col = cols[i], lwd = 2.4)
    points(d$Candidate[i], d$Total[i], col = cols[i], pch = 16)
  }
  points(z$policy$OrderQty, z$policy$Total, pch = 21, cex = 1.7, bg = p45_amber, col = "white")
  if (nrow(d) <= 10) legend("topright", legend = p45_money(d$UnitCost), col = cols, lwd = 2,
                            bty = "n", ncol = ceiling(nrow(d) / 5), cex = .8)
}

p45_lot_report <- function(x, model, discounts = NULL) {
  make <- model == "EPQ"
  tiered <- model == "Discount"
  p <- if (tiered) discounts$policy else p45_policy(x)
  q <- p45_int(p$OrderQty)
  if (make) {
    advice <- paste0(p$ItemCode, ": start a ", q, "-unit production run every ", p45_fmt(p$CycleDays),
                     " working days, releasing the job ", p45_fmt(p$LeadDays), " working days before each start")
  } else {
    advice <- paste0(p$ItemCode, ": order ", q, " units when the inventory position reaches ",
                     p45_int(p$ReorderPosition), " units, about every ", p45_fmt(p$CycleWeeks), " weeks")
  }
  advice <- paste0(advice, ", for a total annual cost of ", p45_money(p$Total), ".")
  quantity <- data.frame(ContinuousQ = p$ContinuousQ, RoundedLot = p$OrderQty,
                         LotsPerYear = p$OrdersPerYear, CycleDays = p$CycleDays, CycleWeeks = p$CycleWeeks)
  costs <- p[, c("Ordering", "Holding", "Relevant", "Purchase", "Total")]
  if (make) names(costs)[c(1, 4)] <- c("Setup", "Production")
  timing <- if (make) {
    p45_table("Run timing and inventory", p[, c("UptimeDays", "DowntimeDays", "MaxInventory", "AverageInventory", "SafetyStock")],
              4, note = "Uptime and downtime are in working days. Safety stock is included in inventory and holding cost.")
  } else {
    p45_table("Reorder point and open orders",
      data.frame(LeadDemand = p$LeadDemand, SafetyStock = p$SafetyStock, Position = p$ReorderPosition,
                 OnTheWay = p$FullCyclesInLead, OnHandTrigger = p$ResidualTrigger), 4,
      note = paste0("Position = rounded lead-time demand + safety stock. On-hand trigger = position minus ",
                    p45_int(p$FullCyclesInLead), " outstanding lots of ", q,
                    " units. At exact cycle multiples, count the due lot just before it arrives."))
  }
  compare <- if (tiered) {
    p45_table("Candidates by price range", discounts$tiers, 4, seq_len(nrow(discounts$tiers)) == discounts$choice,
              "The continuous EOQ is tested before rounding. Solid segments are feasible price ranges. The orange point is the least-cost candidate.")
  }
  inputs <- p[, c("AnnualDemand", if (make) "AnnualProductionRate", "WorkingDays", "UnitCost",
                  "SetupCost", "AnnualHoldingPerUnit", "LeadDays"), drop = FALSE]
  p45_result(advice,
    c("Lot size" = q, if (make) c("Maximum stock" = p45_fmt(p$MaxInventory)) else c("On-hand trigger" = p45_int(p$ResidualTrigger)),
      "Annual total" = p45_money(p$Total)),
    tagList(compare, p45_table("Order policy", quantity, 4), timing,
            p45_table("Annual cost of the rounded policy ($)", costs, 2,
                      note = "Relevant cost includes ordering or setup plus holding. Total also includes the annual cost of the units."),
            p45_table("Inputs after unit conversion", inputs, 4)),
    if (tiered) function() p45_price_plot(x, discounts) else function() p45_stock_plot(p, make),
    p)
}

p45_lot_server <- function(id, model) {
  moduleServer(id, function(input, output, session) {
    read_item <- p45_item_reader(input, session)
    p45_report(output, session, function() {
      item <- read_item()
      tiered <- model == "Discount"
      tier <- if (tiered) p45_tiers(input, if (is.null(item)) input$code else item$itemcode)
      x <- p45_lot_data(input, item, model == "EPQ", tiered, if (tiered) tier$prices[1])
      discounts <- if (tiered) p45_discount(x, tier$lower, tier$prices)
      p45_lot_report(x, model, discounts)
    }, paste0(p45_lower(model), "_policy.csv"))
  })
}

eoq_ui <- function(id) p45_lot_ui(id, "EOQ")
eoq_server <- function(id) p45_lot_server(id, "EOQ")
epq_ui <- function(id) p45_lot_ui(id, "EPQ")
epq_server <- function(id) p45_lot_server(id, "EPQ")
quantity_discount_ui <- function(id) p45_lot_ui(id, "Discount")
quantity_discount_server <- function(id) p45_lot_server(id, "Discount")
