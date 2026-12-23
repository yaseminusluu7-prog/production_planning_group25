# Shared controls and validation for the facility and inventory modules.
# Explicit ASCII case folding keeps ItemCode and InterestRate portable across locales.
p45_lower <- function(x) chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", as.character(x))

p45_check <- function(ok, message) {
  if (!isTRUE(ok)) stop(message, call. = FALSE)
}

p45_num <- function(x, label, positive = FALSE, signed = FALSE, whole = FALSE) {
  # "1,250" could mean 1250 or 1.25, so ask instead of guessing. "12,5" is read as 12.5.
  p45_check(!any(grepl("^[+-]?[1-9][0-9]{0,2}(,[0-9]{3})+$", trimws(as.character(x)))),
            paste(label, "contains a number such as 1,250. Write it without a thousands separator."))
  x <- suppressWarnings(as.numeric(sub(",", ".", trimws(as.character(x)), fixed = TRUE)))
  p45_check(length(x) > 0L && all(is.finite(x)), paste(label, "must contain valid numbers with no missing values."))
  if (positive) p45_check(all(x > 0), paste(label, "must be greater than zero."))
  if (!signed) p45_check(all(x >= 0), paste(label, "cannot be negative."))
  if (whole) p45_check(all(x == floor(x)), paste(label, "must be in whole units."))
  x
}

p45_names <- function(x, label) {
  x <- trimws(as.character(x))
  p45_check(length(x) > 0L && !anyNA(x) && all(nzchar(x)), paste(label, "cannot be blank."))
  p45_check(!anyDuplicated(x), paste(label, "must be unique."))
  x
}

p45_fmt <- function(x, digits = 2L) {
  format(round(x, digits), big.mark = ",", scientific = FALSE, trim = TRUE, nsmall = digits)
}

p45_money <- function(x) paste0("$", p45_fmt(x))
p45_int <- function(x) p45_fmt(x, 0)
p45_teal <- "#087F75"
p45_blue <- "#244D79"
p45_amber <- "#CE711E"
p45_colours <- function(n) grDevices::hcl.colors(n, "Dark 3")

# The browser mirrors spreadsheet edits in a regular Shiny textarea input.
p45_grid <- function(id, label, data, mode = "table", fixed = 1L) {
  txt <- paste(c(paste(names(data), collapse = "\t"),
                 apply(data, 1, function(row) paste(trimws(row), collapse = "\t"))),
               collapse = "\n")
  tags$div(class = "p45-grid", `data-mode` = mode, `data-fixed` = fixed,
           tags$h4(label), textAreaInput(id, NULL, value = txt, rows = 5, width = "100%"))
}

p45_read_grid <- function(txt) {
  p45_check(length(txt) == 1 && nzchar(txt), "Enter a table with at least one data row.")
  d <- utils::read.table(text = txt, header = TRUE, sep = "\t", quote = "", comment.char = "",
                         colClasses = "character", check.names = FALSE, na.strings = character(),
                         fill = TRUE, stringsAsFactors = FALSE, row.names = NULL)
  p45_check(nrow(d) > 0 && ncol(d) >= 2, "The table is empty or incomplete.")
  names(d) <- p45_names(names(d), "Column headings")
  d
}

p45_file <- function(id, label = "Upload CSV or Excel") {
  fileInput(id, label, accept = c(".csv", ".xls", ".xlsx"), width = "100%")
}

p45_read_file <- function(file) {
  p45_check(!is.null(file), "Choose an Excel or CSV file first.")
  ext <- p45_lower(tools::file_ext(file$name))
  path <- file$datapath
  p45_check(ext %in% c("xls", "xlsx", "csv"), "Use a CSV, XLS or XLSX file.")
  d <- tryCatch({
    if (ext == "csv") {
      header <- readLines(path, n = 1L, warn = FALSE)
      sep <- if (grepl(";", header, fixed = TRUE)) ";" else ","
      utils::read.csv(path, sep = sep, colClasses = "character", check.names = FALSE,
                      na.strings = character(), fileEncoding = "UTF-8-BOM")
    } else {
      as.data.frame(readxl::read_excel(path, col_types = "text", .name_repair = "minimal"),
                    check.names = FALSE, stringsAsFactors = FALSE)
    }
  }, error = function(e) stop("The file could not be read. Check the format and first row of headings.", call. = FALSE))
  p45_check(nrow(d) > 0L, "The uploaded table has no data rows.")
  for (j in seq_along(d)) d[[j]] <- trimws(as.character(d[[j]]))
  names(d) <- p45_names(gsub("[^a-z0-9]", "", p45_lower(names(d))), "File headings")
  d
}

p45_column <- function(data, key, label = key, fallback = NULL) {
  for (k in key) {
    clean <- gsub("[^a-z0-9]", "", p45_lower(k))
    if (clean %in% names(data)) return(data[[clean]])
  }
  if (!is.null(fallback)) return(fallback)
  stop(paste("Missing column:", label[1]), call. = FALSE)
}

# A table may mark individual cells or complete rows. Shiny escapes all user data.
p45_table <- function(title, data, digits = 2, marked = NULL, note = NULL) {
  d <- as.data.frame(data, check.names = FALSE, stringsAsFactors = FALSE)
  cols <- lapply(d, function(x) {
    if (!is.numeric(x)) return(as.character(x))
    places <- if (all(!is.finite(x) | x == round(x))) 0 else digits
    ifelse(is.na(x), "-", ifelse(is.infinite(x), "Open", p45_fmt(x, places)))
  })
  if (is.null(marked)) marked <- matrix(FALSE, nrow(d), ncol(d))
  if (is.null(dim(marked))) marked <- matrix(marked, nrow(d), ncol(d))
  headings <- gsub("([a-z])([A-Z])", "\\1 \\2", names(d))
  headings <- sub(" Pct$", " (%)", headings)
  headings <- sub(" Qty$", " quantity", headings)
  tags$section(class = "p45-section",
    tags$h4(title),
    if (!is.null(note)) tags$p(class = "p45-hint", note),
    tags$div(class = "p45-scroll",
      tags$table(class = "p45-table",
        tags$thead(tags$tr(lapply(headings, function(x) tags$th(x)))),
        tags$tbody(lapply(seq_len(nrow(d)), function(i) {
          tags$tr(lapply(seq_len(ncol(d)), function(j) {
            tags$td(class = if (isTRUE(marked[i, j])) "p45-mark", cols[[j]][i])
          }))
        }))
      )
    )
  )
}

p45_page <- function(ns, title, subtitle, controls, category) {
  tags$div(class = "p45",
    tags$div(class = "p45-heading", tags$div(class = "p45-label", category),
             tags$h2(title), tags$p(subtitle)),
    tags$div(class = "p45-columns",
      tags$div(class = "p45-inputs", controls),
      tags$div(class = "p45-results", uiOutput(ns("report")))
    )
  )
}

p45_result <- function(summary, metrics, details, chart, export = NULL) {
  list(summary = summary, metrics = metrics, details = details, chart = chart, export = export)
}

p45_report <- function(output, session, calculate, filename = NULL) {
  ns <- session$ns
  result <- reactive({
    tryCatch(calculate(), error = function(e) list(problem = conditionMessage(e)))
  })
  output$report <- renderUI({
    x <- result()
    if (!is.null(x$problem)) {
      return(tags$div(class = "p45-warning", role = "alert", tags$strong("Check your inputs"), tags$p(x$problem)))
    }
    tagList(
      tags$div(class = "p45-summary", role = "status", x$summary),
      tags$div(class = "p45-metrics", lapply(seq_along(x$metrics), function(i) {
        tags$div(tags$span(names(x$metrics)[i]), tags$strong(unname(x$metrics[i])))
      })),
      if (!is.null(filename)) downloadButton(ns("download"), "Download results (CSV)", class = "p45-export"),
      tags$div(class = "p45-chart", plotOutput(ns("chart"), height = "325px")),
      x$details
    )
  })
  output$chart <- renderPlot({
    x <- result()
    req(is.null(x$problem))
    par(mar = c(4.5, 5, 2.7, 1.3), mgp = c(2.8, 0.9, 0), las = 1,
        col.axis = "#41576C", col.lab = "#254157", col.main = "#143A53",
        bty = "l", cex.axis = .88, cex.main = 1.05, family = "sans")
    x$chart()
  }, res = 96)
  if (!is.null(filename)) {
    output$download <- downloadHandler(
      filename = function() filename,
      content = function(path) {
        d <- result()$export
        req(!is.null(d))
        # Prevent spreadsheet programs from interpreting a text label as a formula.
        for (j in seq_along(d)) {
          if (is.character(d[[j]])) d[[j]] <- sub("^([=+@-])", "'\\1", d[[j]])
        }
        utils::write.csv(d, path, row.names = FALSE, na = "", fileEncoding = "UTF-8")
      }
    )
  }
  invisible(result)
}

p45_bars <- function(values, labels, title, measure, selected = NULL) {
  if (is.null(selected)) selected <- rep(FALSE, length(values))
  par(mar = c(4.2, 6.6, 2.5, 1))
  idx <- rev(seq_along(values))
  barplot(values[idx], names.arg = abbreviate(labels[idx], minlength = 9), horiz = TRUE,
          col = ifelse(selected[idx], p45_teal, "#9ABACB"), border = NA,
          xlim = c(0, max(1, values) * 1.1), main = title, xlab = measure,
          cex.names = max(.5, min(.88, 12 / length(values))))
}
