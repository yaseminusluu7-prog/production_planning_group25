# Assignment 4: Facility location
facility_location_ui <- function(id) {
  ns <- NS(id)
  navbarMenu("Facility Location",
    tabPanel("Factor Rating & Break-even",
      tabsetPanel(tabPanel("Weighted factor rating", factor_rating_ui(ns("rating"))),
                  tabPanel("Break-even analysis", break_even_ui(ns("cost"))))),
    tabPanel("Load-distance & Centre of Gravity", load_distance_ui(ns("load"))),
    tabPanel("Single New Facility", single_facility_ui(ns("single"))))
}

facility_location_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    factor_rating_server("rating")
    break_even_server("cost")
    load_distance_server("load")
    single_facility_server("single")
  })
}

p45_rating <- function(d) {
  factors <- p45_names(d[[1]], "Factors")
  w <- p45_num(d[[2]], "Weights")
  p45_check(sum(w) > 0, "At least one factor weight must be positive.")
  w <- w / sum(w)
  raw <- as.matrix(d[, -(1:2), drop = FALSE])
  scores <- matrix(p45_num(raw, "Site scores"), nrow(d), dimnames = list(factors, colnames(raw)))
  weighted <- scores * w
  score <- colSums(weighted)
  ranked <- data.frame(Rank = rank(-score, ties.method = "min"), Site = names(score),
                       Score = as.numeric(score), row.names = NULL)
  list(ranking = ranked[order(ranked$Rank), , drop = FALSE],
       parts = data.frame(Factor = factors, Weight = w, weighted, check.names = FALSE))
}

factor_rating_ui <- function(id) {
  ns <- NS(id)
  d <- data.frame(Factor = c("Labour", "Access", "Utilities", "Market"), Weight = c(35, 25, 15, 25),
                  North = c(80, 70, 90, 75), East = c(70, 85, 80, 90), South = c(85, 65, 75, 80))
  p45_page(ns, "Weighted factor rating", "Compare sites on a common score scale. Higher scores are better.",
    tagList(helpText("Edit site names in the header. Weights are normalized to sum to one."),
            p45_grid(ns("ratings"), "Factors, weights and site scores", d, "wide", fixed = 2L)),
    "Facility location")
}

factor_rating_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      z <- p45_rating(p45_read_grid(input$ratings))
      r <- z$ranking
      p45_result(paste0("Highest weighted score: ", paste(r$Site[r$Rank == 1], collapse = ", "), "."),
        c("Best score" = p45_fmt(r$Score[1]), "Factors" = nrow(z$parts), "Sites" = nrow(r)),
        tagList(p45_table("Site ranking", r, marked = r$Rank == 1),
                p45_table("Weighted contributions", z$parts, 4)),
        function() p45_bars(r$Score, r$Site, "Site comparison", "Weighted score", r$Rank == 1))
    })
  })
}

p45_break_even <- function(d, volume) {
  site <- p45_names(d[[1]], "Sites")
  p45_check(length(site) >= 2, "Enter at least two sites.")
  f <- p45_num(d[[2]], "Fixed costs")
  v <- p45_num(d[[3]], "Variable costs")
  volume <- p45_num(volume, "Volume")
  totals <- f + v * volume
  pairs <- utils::combn(seq_along(site), 2L)
  cross <- do.call(rbind, lapply(seq_len(ncol(pairs)), function(k) {
    i <- pairs[1, k]
    j <- pairs[2, k]
    x <- NA_real_
    if (v[i] == v[j]) {
      status <- if (f[i] == f[j]) "Identical lines" else "Parallel lines"
    } else {
      x <- (f[j] - f[i]) / (v[i] - v[j])
      status <- if (x < 0) "Negative volume" else if (f[i] + x * v[i] <= min(f + x * v) + 1e-8) {
        "Lowest cost at crossing"
      } else "Another site costs less"
    }
    data.frame(First = site[i], Second = site[j], Volume = x, Cost = f[i] + v[i] * x, Status = status)
  }))
  list(sites = data.frame(Site = site, Fixed = f, Variable = v, Total = totals),
       cross = cross, volume = volume, best = abs(totals - min(totals)) <= 1e-8)
}

break_even_ui <- function(id) {
  ns <- NS(id)
  d <- data.frame(Site = c("North", "East", "South"), Fixed = c(30000, 60000, 100000), Variable = c(18, 11, 8))
  p45_page(ns, "Break-even analysis", "Compare total costs at the planned volume and identify every pairwise crossover.",
    tagList(numericInput(ns("volume"), "Planned volume (units)", 7000, min = 0),
            p45_grid(ns("sites"), "Fixed cost ($) and variable cost ($/unit)", d)), "Facility location")
}

break_even_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      z <- p45_break_even(p45_read_grid(input$sites), input$volume)
      s <- z$sites
      p45_result(paste0("At ", p45_fmt(z$volume, 1), " units, the lowest-cost choice is ",
                        paste(s$Site[z$best], collapse = " / "), " at ", p45_money(min(s$Total)), "."),
        c("Lowest cost" = p45_money(min(s$Total)), "Sites compared" = nrow(s),
          "Nonnegative crossings" = sum(z$cross$Volume >= 0, na.rm = TRUE)),
        tagList(p45_table("Costs at the planned volume ($)", s, marked = z$best),
                p45_table("Crossover volumes", z$cross, 3)),
        function() {
          cols <- p45_colours(nrow(s))
          xmax <- 1.15 * max(1, z$volume, z$cross$Volume, na.rm = TRUE)
          ymax <- max(1, s$Fixed + s$Variable * xmax)
          plot(NA_real_, xlim = c(0, xmax), ylim = c(0, 1.13 * ymax), xlab = "Volume (units)",
               ylab = "Total cost ($)", main = "Fixed cost + variable cost x volume")
          for (i in seq_len(nrow(s))) abline(s$Fixed[i], s$Variable[i], col = cols[i], lwd = 2.3)
          abline(v = z$volume, lty = 2, col = p45_blue)
          points(z$cross$Volume, z$cross$Cost, pch = 21, bg = "white", col = p45_blue)
          points(z$volume, min(s$Total), pch = 19, col = p45_blue, cex = 1.4)
          legend("topleft", s$Site, col = cols, lwd = 2, bty = "n", cex = .82, ncol = min(3, nrow(s)))
        })
    })
  })
}

p45_points_ui <- function(ns) {
  d <- data.frame(Point = c("A", "B", "C", "D"), X = c(1, 3, 7, 8),
                  Y = c(2, 8, 6, 1), Load = c(20, 30, 35, 15))
  p45_grid(ns("points"), "Existing points and loads", d)
}

p45_points <- function(d) {
  xy <- p45_coords(d, "Point names")
  w <- p45_num(d[[4]], "Loads")
  p45_check(sum(w) > 0, "At least one load must be positive.")
  list(xy = xy, w = w, gravity = colSums(xy * w) / sum(w))
}

p45_distance <- function(point, xy, metric) {
  delta <- sweep(xy, 2, point, "-")
  if (metric == "Rectilinear") rowSums(abs(delta)) else sqrt(rowSums(delta^2))
}

p45_ld <- function(points, sites, metric) {
  values <- apply(sites, 1, function(point) sum(points$w * p45_distance(point, points$xy, metric)))
  data.frame(Site = rownames(sites), X = sites[, 1], Y = sites[, 2], Score = as.numeric(values),
             Rank = rank(values, ties.method = "min"), row.names = NULL)
}

p45_map <- function(p, extra, labels, title) {
  all_xy <- rbind(p$xy, extra)
  plot(all_xy, type = "n", xlab = "X", ylab = "Y", main = title,
       xlim = extendrange(all_xy[, 1], f = .2), ylim = extendrange(all_xy[, 2], f = .2))
  grid(col = "#E4EBF0")
  points(p$xy, pch = 21, bg = "#BACEDC", col = p45_blue, cex = 1 + 1.6 * sqrt(p$w / max(p$w)))
  text(p$xy, labels = rownames(p$xy), pos = 1, cex = .8, col = p45_blue)
  cols <- rep(c(p45_amber, p45_teal, p45_blue), length.out = nrow(extra))
  points(extra, pch = 18, col = cols, cex = 1.6)
  text(extra, labels = labels, pos = rep(c(3, 4, 2), length.out = nrow(extra)), cex = .8, col = cols)
}

load_distance_ui <- function(id) {
  ns <- NS(id)
  candidates <- data.frame(Site = c("North", "South", "West"), X = c(5, 6, 3), Y = c(6, 2, 4))
  p45_page(ns, "Load-distance and centre of gravity", "Rank the candidates by total load times distance.",
    tagList(radioButtons(ns("metric"), "Distance metric", c("Rectilinear", "Euclidean"), inline = TRUE),
            p45_points_ui(ns), p45_grid(ns("sites"), "Candidate sites", candidates)),
    "Facility location")
}

load_distance_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      p <- p45_points(p45_read_grid(input$points))
      sites <- p45_coords(p45_read_grid(input$sites), "Candidate sites")
      ld <- p45_ld(p, sites, input$metric)
      ld <- ld[order(ld$Rank), ]
      p45_result(paste0("The lowest ", tolower(input$metric), " load-distance score belongs to ",
                        paste(ld$Site[ld$Rank == 1], collapse = " / "), "."),
        c("Gravity X" = p45_fmt(p$gravity[1], 3), "Gravity Y" = p45_fmt(p$gravity[2], 3),
          "Best score" = p45_fmt(ld$Score[1])),
        p45_table("Load-distance ranking", ld, 3, marked = ld$Rank == 1),
        function() p45_map(p, rbind(p$gravity, sites), c("Gravity", rownames(sites)), "Existing points and candidates"))
    })
  })
}

# Independent weighted medians minimize the rectilinear objective. When exactly
# half of the weight has accumulated, the entire gap to the next point is optimal.
p45_median <- function(x, w, ids) {
  idx <- order(x)
  idx <- idx[w[idx] > 0]
  cum <- cumsum(w[idx])
  half <- sum(w) / 2
  k <- which(cum >= half)[1]
  right <- if (cum[k] == half && k < length(idx)) k + 1L else k
  list(value = unname(x[idx[k]]), upper = unname(x[idx[right]]),
       table = data.frame(Point = ids[idx], Coordinate = x[idx], Load = w[idx],
                          Cumulative = cum, Half = half, row.names = NULL), k = k)
}

# Modified Weiszfeld step: coincident points contribute their combined weight to
# the subgradient test. This avoids division by zero even at the starting point.
p45_weiszfeld <- function(p, tolerance = 1e-7, limit = 1000L) {
  x <- p$gravity
  distance <- function(z) p45_distance(z, p$xy, "Euclidean")
  trace <- matrix(NA_real_, limit + 1L, 5L)
  trace[1, ] <- c(0, x, sum(p$w * distance(x)), 0)
  converged <- FALSE
  for (iter in seq_len(limit)) {
    d <- distance(x)
    keep <- d > 1e-12 & p$w > 0
    at_x <- sum(p$w[d <= 1e-12])
    y <- x
    if (any(keep)) {
      weights <- p$w[keep] / d[keep]
      target <- colSums(p$xy[keep, , drop = FALSE] * weights) / sum(weights)
      residual <- sqrt(sum((target - x)^2)) * sum(weights)
      if (residual > at_x) y <- x + (1 - at_x / residual) * (target - x)
    }
    step <- sqrt(sum((y - x)^2))
    trace[iter + 1L, ] <- c(iter, y, sum(p$w * distance(y)), step)
    x <- y
    if (step <= tolerance) {
      converged <- TRUE
      break
    }
  }
  log <- as.data.frame(trace[seq_len(iter + 1L), , drop = FALSE])
  names(log) <- c("Iteration", "X", "Y", "Objective", "Step")
  list(point = x, log = log, converged = converged)
}

single_facility_ui <- function(id) {
  ns <- NS(id)
  p45_page(ns, "Single new facility", "Find a continuous location for both rectilinear and Euclidean distances.",
    tagList(p45_points_ui(ns),
            helpText("The weighted median tables omit zero loads. Weiszfeld starts at the centre of gravity and stops at a step of 0.0000001 or after 1,000 iterations.")),
    "Facility location")
}

single_facility_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    p45_report(output, session, function() {
      p <- p45_points(p45_read_grid(input$points))
      mx <- p45_median(p$xy[, 1], p$w, rownames(p$xy))
      my <- p45_median(p$xy[, 2], p$w, rownames(p$xy))
      median <- c(mx$value, my$value)
      fit <- p45_weiszfeld(p)
      costs <- c(sum(p$w * p45_distance(median, p$xy, "Rectilinear")), tail(fit$log$Objective, 1))
      solutions <- data.frame(Metric = c("Rectilinear", "Euclidean"), X = c(median[1], fit$point[1]),
                              Y = c(median[2], fit$point[2]), Objective = costs)
      interval <- paste0("Optimal rectilinear ranges: X [", mx$value, ", ", mx$upper,
                         "], Y [", my$value, ", ", my$upper, "]. The table uses the lower endpoints.")
      point <- function(v) paste0("(", paste(p45_fmt(v, 3), collapse = ", "), ")")
      note <- if (fit$converged) "Converged." else "Iteration limit reached. The Euclidean point is approximate."
      p45_result(paste0("Use ", point(median), " for rectilinear travel or ", point(fit$point),
                        " for Euclidean travel. ", note),
        c("Rectilinear cost" = p45_fmt(costs[1]), "Euclidean cost" = p45_fmt(costs[2]),
          "Iterations" = nrow(fit$log) - 1),
        tagList(p45_table("Minisum solutions", solutions, 5, note = interval),
                p45_table("X coordinates in ascending order", mx$table, 4, seq_len(nrow(mx$table)) == mx$k),
                p45_table("Y coordinates in ascending order", my$table, 4, seq_len(nrow(my$table)) == my$k),
                p45_table("Weiszfeld iterations", fit$log, 8, note = "Iteration 0 is the centre of gravity.")),
        function() p45_map(p, rbind(p$gravity, median, fit$point),
                            c("Gravity", "Median", "Weiszfeld"), "Continuous location solutions"))
    })
  })
}
