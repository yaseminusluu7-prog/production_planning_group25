# Assignment 5: shared navigation, file readers and ABC analysis
inventory_planning_ui <- function(id) {
  ns <- NS(id)
  navbarMenu("Inventory Planning",
    tabPanel("ABC Analysis", abc_analysis_ui(ns("abc"))),
    tabPanel("EOQ & Reorder Point", eoq_ui(ns("eoq"))),
    tabPanel("Production Lot Size (EPQ)", epq_ui(ns("epq"))),
    tabPanel("All-units Quantity Discount", quantity_discount_ui(ns("discount"))),
    tabPanel("Single Period (Newsvendor)", newsvendor_ui(ns("news"))))
}

inventory_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    abc_analysis_server("abc")
    eoq_server("eoq")
    epq_server("epq")
    quantity_discount_server("discount")
    newsvendor_server("news")
  })
}

p45_units_ui <- function(ns, id, label, selected) {
  selectInput(ns(id), label, choices = c("Day" = "day", "Week" = "week", "Month" = "month", "Year" = "year"),
              selected = selected, selectize = FALSE)
}

p45_duo <- function(a, b) tags$div(class = "p45-duo", a, b)

p45_input_mode <- function(ns, key, manual = "Manual", upload = "Upload file") {
  radioButtons(ns(key), NULL, choices = setNames(c("manual", "file"), c(manual, upload)),
               inline = TRUE, selected = "manual")
}

p45_item_ui <- function(ns, controls, hint) {
  tagList(
    tags$h4("Item data"), p45_input_mode(ns, "mode"),
    conditionalPanel("input.mode == 'manual'", ns = ns,
      textInput(ns("code"), "Item code", "P-101"), controls),
    conditionalPanel("input.mode == 'file'", ns = ns, p45_file(ns("file")),
      selectInput(ns("row"), "Choose item", choices = character(0), selectize = FALSE),
      helpText(hint))
  )
}

p45_item_reader <- function(input, session) {
  uploaded <- reactive({
    d <- p45_read_file(input$file)
    d$itemcode <- p45_names(p45_column(d, c("ItemCode", "Item", "Code")), "Item codes")
    d
  })
  observeEvent(input$file, {
    choices <- tryCatch(uploaded()$itemcode, error = function(e) character(0))
    updateSelectInput(session, "row", choices = choices, selected = head(choices, 1L))
  })
  reactive({
    if (!identical(input$mode, "file")) return(NULL)
    d <- uploaded()
    p45_check(length(input$row) == 1 && input$row %in% d$itemcode, "Select an item from the uploaded file.")
    d[d$itemcode == input$row, , drop = FALSE]
  })
}

p45_abc_plot <- function(d, a, b) {
  n <- nrow(d)
  cols <- c(A = p45_teal, B = "#6592B0", C = "#D6A35C")
  par(mar = c(5.3, 5.2, 3, 4.7))
  show <- unique(round(seq(1, n, length.out = min(n, 20))))
  labels <- rep("", n)
  labels[show] <- substr(d$ItemCode[show], 1, 12)
  mid <- as.numeric(barplot(d$AnnualValue, names.arg = labels, las = 2, col = unname(cols[d$Class]),
              border = NA, ylab = "Annual value ($)", main = "Annual value and cumulative share",
              cex.names = .73, ylim = c(0, max(d$AnnualValue) * 1.12)))
  limits <- par("usr")[3:4]
  scaled <- function(p) limits[1] + diff(limits) * p / 105
  abline(h = scaled(c(a, b)), col = "#ABAFB4", lty = 3)
  lines(mid, scaled(d$CumulativePct), type = if (n < 65) "o" else "l",
        lwd = 2, pch = 16, cex = .63, col = p45_blue)
  ticks <- seq(0, 100, by = 20)
  axis(4, at = scaled(ticks), labels = paste0(ticks, "%"), las = 1, cex.axis = .75)
  legend("right", legend = names(cols), fill = cols, bty = "n", cex = .78, border = NA)
}

abc_analysis_ui <- function(id) {
  ns <- NS(id)
  d <- data.frame(ItemCode = paste0("P-", 101:108),
                  AnnualDemand = c(2000, 1250, 800, 600, 500, 300, 200, 100),
                  UnitCost = c(20, 20, 15, 15, 12, 15, 10, 15))
  p45_page(ns, "ABC analysis", "Rank items by annual dollar volume and set the two cumulative value limits.",
    tagList(
      p45_duo(numericInput(ns("a"), "A limit (%)", 80, min = 0, max = 100),
              numericInput(ns("b"), "B limit (%)", 95, min = 0, max = 100)),
      p45_input_mode(ns, "mode", "Editable list"),
      conditionalPanel("input.mode == 'manual'", ns = ns, p45_grid(ns("items"), "Item list", d)),
      conditionalPanel("input.mode == 'file'", ns = ns, p45_file(ns("file")),
                       helpText("Required columns: ItemCode, AnnualDemand and UnitCost.")),
      helpText("Class A ends at the first limit and class B at the second. An item crossing a limit enters the next class.")
    ), "Inventory planning")
}

abc_analysis_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      if (identical(input$mode, "file")) {
        d <- p45_read_file(input$file)
        code <- p45_column(d, c("ItemCode", "Item", "Code"))
        demand <- p45_column(d, c("AnnualDemand", "Demand"))
        cost <- p45_column(d, c("UnitCost", "Cost"))
      } else {
        d <- p45_read_grid(input$items)
        code <- d[[1]]
        demand <- d[[2]]
        cost <- d[[3]]
      }
      a <- input$a
      b <- input$b
      z <- p45_abc(code, demand, cost, a, b)
      groups <- c("A", "B", "C")
      totals <- data.frame(Class = groups, Items = as.integer(table(factor(z$Class, levels = groups))),
                           SharePct = vapply(groups, function(k) sum(z$SharePct[z$Class == k]), numeric(1)))
      advice <- if (totals$Items[1] > 0) {
        paste0("Class A includes ", totals$Items[1], " item(s) covering ",
               p45_fmt(totals$SharePct[1], 1), "% of annual dollar volume.")
      } else {
        "The largest item exceeds the A limit, so no item falls in class A under the selected limits."
      }
      p45_result(advice,
        c("Annual volume" = p45_money(sum(z$AnnualValue)), "Items" = nrow(z),
          "Class A items" = totals$Items[1]),
        tagList(p45_table("Value by class", totals), p45_table("Items in descending value order", z, 3,
                                                                marked = z$Class == "A")),
        function() p45_abc_plot(z, a, b), z)
    }, "abc_analysis.csv")
  })
}
