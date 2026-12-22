# Assignment 4: Facility layout
facility_layout_ui <- function(id) {
  ns <- NS(id)
  navbarMenu("Facility Layout",
    tabPanel("From-to Chart", from_to_ui(ns("from"))),
    tabPanel("Machine Assignment", machine_assignment_ui(ns("assign"))),
    tabPanel("Pairwise Exchange", pairwise_exchange_ui(ns("craft"))))
}

facility_layout_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    from_to_server("from")
    machine_assignment_server("assign")
    pairwise_exchange_server("craft")
  })
}

p45_flow_example <- function() {
  data.frame(Department = c("A", "B", "C", "D"), A = c(0, 12, 5, 35),
             B = c(18, 0, 40, 7), C = c(9, 31, 0, 15), D = c(42, 5, 10, 0))
}

p45_matrix <- function(d, label, square = FALSE, prohibited = FALSE) {
  ids <- p45_names(d[[1]], "Row names")
  vals <- as.matrix(d[, -1, drop = FALSE])
  if (square) {
    p45_check(nrow(vals) == ncol(vals) && identical(ids, colnames(vals)),
              paste(label, "requires the same department names in rows and columns."))
  }
  bad <- toupper(trimws(as.vector(vals))) == "M" & prohibited
  vals[bad] <- "0"
  m <- matrix(p45_num(vals, label), nrow(vals), dimnames = list(ids, colnames(vals)))
  m[bad] <- Inf
  m
}

p45_from_to <- function(trips, distances, rate) {
  p45_check(identical(dimnames(trips), dimnames(distances)),
            "Use the same departments in the same order for both tables.")
  costs <- trips * distances * p45_num(rate, "Unit distance cost")
  list(costs = costs, rows = rowSums(costs), columns = colSums(costs), total = sum(costs))
}

from_to_ui <- function(id) {
  ns <- NS(id)
  distance <- data.frame(Department = LETTERS[1:4], A = c(0, 6, 4, 10), B = c(6, 0, 10, 4),
                         C = c(4, 10, 0, 6), D = c(10, 4, 6, 0))
  p45_page(ns, "From-to chart", "Compute material handling costs for directed trips between departments.",
    tagList(
      numericInput(ns("rate"), "Cost per trip per distance unit ($)", 1.5, min = 0),
      numericInput(ns("top"), "Number of largest cells to mark", 3, min = 1, step = 1),
      helpText("Rows are origins, columns are destinations. Keep both tables in the same order."),
      p45_grid(ns("trips"), "Number of trips", p45_flow_example(), "square"),
      p45_grid(ns("distance"), "Distance between departments", distance, "square")
    ), "Facility layout")
}

from_to_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      tmat <- p45_matrix(p45_read_grid(input$trips), "Trips", TRUE)
      dmat <- p45_matrix(p45_read_grid(input$distance), "Distances", TRUE)
      top <- p45_num(input$top, "Number of cells", positive = TRUE, whole = TRUE)
      z <- p45_from_to(tmat, dmat, input$rate)
      m <- z$costs
      cutoff <- sort(as.vector(m), decreasing = TRUE)[min(top, length(m))]
      extended <- rbind(cbind(m, Total = z$rows), Total = c(z$columns, z$total))
      out <- data.frame(From = rownames(extended), extended, check.names = FALSE, row.names = NULL)
      marked <- matrix(FALSE, nrow(out), ncol(out))
      marked[seq_len(nrow(m)), 1 + seq_len(ncol(m))] <- m >= cutoff & m > 0
      p45_result(
        paste0("The layout costs ", p45_money(z$total), " for ", p45_fmt(sum(tmat), 1), " trips."),
        c("Total cost" = p45_money(z$total), "Largest cell" = p45_money(max(m)),
          "Directed routes" = sum(tmat > 0)),
        p45_table("From-to costs ($)", out, marked = marked,
                  note = "Trips x distance x unit rate. Highlighting includes ties and excludes totals and zeros."),
        function() p45_bars(z$rows, rownames(m), "Cost by origin", "Handling cost ($)", z$rows == max(z$rows)))
    })
  })
}

# Hungarian shortest augmenting path formulation. Column 1 is the root of the
# alternating tree. An infinite edge can never become part of a matching.
p45_hungarian <- function(cost) {
  n <- ncol(cost)
  real <- nrow(cost)
  p45_check(real <= n, "Add more locations. Each machine needs its own location.")
  if (real < n) {
    cost <- rbind(cost, matrix(0, n - real, n,
                  dimnames = list(paste("Dummy", seq_len(n - real)), colnames(cost))))
  }
  u <- numeric(n)
  v <- numeric(n + 1L)
  owner <- integer(n + 1L)
  parent <- integer(n + 1L)
  for (i in seq_len(n)) {
    owner[1] <- i
    j <- 1L
    used <- rep(FALSE, n + 1L)
    slack <- rep(Inf, n + 1L)
    repeat {
      used[j] <- TRUE
      row <- owner[j]
      free <- which(!used)
      reduced <- cost[row, free - 1L] - u[row] - v[free]
      update <- reduced < slack[free]
      better <- free[update]
      slack[better] <- reduced[update]
      parent[better] <- j
      next_col <- free[which.min(slack[free])]
      delta <- slack[next_col]
      p45_check(is.finite(delta), "No feasible assignment exists. Check the forbidden M cells.")
      u[owner[used]] <- u[owner[used]] + delta
      v[used] <- v[used] - delta
      slack[free] <- slack[free] - delta
      j <- next_col
      if (owner[j] == 0L) break
    }
    repeat {
      back <- parent[j]
      owner[j] <- owner[back]
      j <- back
      if (j == 1L) break
    }
  }
  assignment <- match(seq_len(n), owner[-1L])
  value <- cost[cbind(seq_len(n), assignment)]
  data.frame(Machine = rownames(cost), Location = colnames(cost)[assignment], Cost = value,
             Status = ifelse(seq_len(n) > real, "Unused location", "Assigned"), row.names = NULL)
}

machine_assignment_ui <- function(id) {
  ns <- NS(id)
  costs <- data.frame(Machine = c("M1", "M2", "M3"), L1 = c(9, 6, 5), L2 = c(2, "M", 8),
                      L3 = c(7, 3, 1), L4 = c("M", 7, 8))
  p45_page(ns, "Machine assignment", "Minimize assignment cost using the Hungarian method.",
    tagList(helpText("Enter costs or M for a forbidden pair. Edit location names in the header. Unused locations receive zero-cost dummy machines."),
            p45_grid(ns("cost"), "Machine and location costs ($)", costs, "wide")), "Facility layout")
}

machine_assignment_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      m <- p45_matrix(p45_read_grid(input$cost), "Costs (use M to block a pair)", prohibited = TRUE)
      z <- p45_hungarian(m)
      p45_result(paste0("Assign the ", nrow(m), " machines as shown for a minimum cost of ",
                        p45_money(sum(z$Cost)), "."),
        c("Minimum cost" = p45_money(sum(z$Cost)), "Dummy machines" = ncol(m) - nrow(m),
          "Forbidden pairs" = sum(is.infinite(m))),
        p45_table("Optimal assignment", z),
        function() p45_bars(z$Cost, paste(z$Machine, z$Location, sep = " / "),
                             "Cost of assigned pairs", "Cost ($)", z$Status == "Assigned"))
    })
  })
}

p45_coords <- function(d, label) {
  ids <- p45_names(d[[1]], label)
  xy <- cbind(X = p45_num(d[[2]], "X coordinates", signed = TRUE),
              Y = p45_num(d[[3]], "Y coordinates", signed = TRUE))
  rownames(xy) <- ids
  xy
}

p45_craft <- function(xy, flow) {
  p45_check(nrow(xy) >= 2, "Enter two or more departments.")
  p45_check(setequal(rownames(xy), rownames(flow)), "Match the department names in the coordinates and flow tables.")
  flow <- flow[rownames(xy), rownames(xy), drop = FALSE]
  score <- function(z) sum(flow * as.matrix(stats::dist(z, method = "manhattan")))
  pairs <- utils::combn(nrow(xy), 2L)
  swap <- function(z, pair) {
    z[pair, ] <- z[rev(pair), , drop = FALSE]
    z
  }
  history <- list()
  path <- score(xy)
  repeat {
    old <- tail(path, 1L)
    candidate <- apply(pairs, 2L, function(pair) score(swap(xy, pair)))
    k <- which.min(candidate)
    improve <- candidate[k] < old - 1e-12 * max(1, abs(old))
    history[[length(path)]] <- data.frame(
      Iteration = length(path), First = rownames(xy)[pairs[1, ]], Second = rownames(xy)[pairs[2, ]],
      Before = old, Candidate = candidate, Saving = old - candidate,
      Applied = ifelse(improve & seq_along(candidate) == k, "Yes", "No"))
    if (!improve) break
    xy <- swap(xy, pairs[, k])
    path <- c(path, candidate[k])
  }
  list(final = xy, path = path, log = do.call(rbind, history))
}

pairwise_exchange_ui <- function(id) {
  ns <- NS(id)
  points <- data.frame(Department = LETTERS[1:4], X = c(0, 6, 0, 6), Y = c(0, 0, 4, 4))
  p45_page(ns, "Pairwise exchange", "Swap the best pair of centroids until no exchange reduces the flow-distance score.",
    tagList(p45_grid(ns("xy"), "Department centroids", points),
            helpText("Use the same names in both tables. Each directional flow is counted once."),
            p45_grid(ns("flow"), "Directed flows", p45_flow_example(), "square")), "Facility layout")
}

pairwise_exchange_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      xy <- p45_coords(p45_read_grid(input$xy), "Departments")
      flow <- p45_matrix(p45_read_grid(input$flow), "Flows", TRUE)
      z <- p45_craft(xy, flow)
      final <- tail(z$path, 1)
      layout <- data.frame(Department = rownames(xy), InitialX = xy[, 1], InitialY = xy[, 2],
                           FinalX = z$final[, 1], FinalY = z$final[, 2])
      p45_result(paste0("After ", length(z$path) - 1, " improving swaps the score is ", p45_fmt(final),
                        " and no single swap lowers it further."),
        c("Initial cost" = p45_fmt(z$path[1]), "Final cost" = p45_fmt(final),
          "Savings" = p45_fmt(z$path[1] - final)),
        tagList(p45_table("Centroids before and after", layout),
                p45_table("Every candidate exchange", z$log, marked = z$log$Applied == "Yes",
                          note = "The last iteration tests all pairs again and confirms the stopping condition.")),
        function() {
          step <- seq_along(z$path) - 1
          plot(step, z$path, type = "o", pch = 19, lwd = 2.5, col = p45_teal, xaxt = "n",
               xlab = "Number of accepted exchanges", ylab = "Flow x distance", main = "Layout cost")
          axis(1, at = step)
        })
    })
  })
}
