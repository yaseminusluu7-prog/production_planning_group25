# Run from the project root in a fresh R session:  source("tests/check.R")
# Checks the calculations of every module, the example files and input warnings.
library(shiny)
for (f in list.files("R", pattern = "[.]R$", full.names = TRUE)) source(f)

passed <- 0
expect <- function(ok, name) {
  if (!isTRUE(ok)) stop("FAILED: ", name, call. = FALSE)
  passed <<- passed + 1
  cat("ok  ", name, "\n")
}
near <- function(a, b, tol = 1e-6) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol, scale = 1))
fails <- function(expr) inherits(try(expr, silent = TRUE), "try-error")
upload <- function(path) list(name = basename(path), datapath = path)
ex <- function(...) file.path("examples", ...)

# ---- Assignment 2: forecasting ------------------------------------------------
y <- c(200, 250, 175, 186, 225, 285, 305, 190)
expect(near(ma_forecast(y, 3)[4:8], c(208.333333, 203.666667, 195.333333, 232, 271.666667), 1e-5), "moving average")
expect(near(wma_forecast(y, c(.5, .3, .2))[4], .5 * 175 + .3 * 250 + .2 * 200), "weighted moving average, most recent first")
expect(near(ses_forecast(y, .1, 200)$f[1:4], c(200, 200, 205, 202)), "simple exponential smoothing")
w <- best_wma_weights(y, 3, "MSE")
expect(near(sum(w), 1) && error_values(y, wma_forecast(y, w))[["MSE"]] <= error_values(y, wma_forecast(y, c(.5, .3, .2)))[["MSE"]],
       "weight search beats the manual weights")
expect(near(holt_forecast(200 + 10 * 1:8, .1, .1, 200, 10)$f, 200 + 10 * 1:8), "Holt reproduces a perfect trend")
f4 <- quick_dirty_factors(rep(c(5, 10, 15, 10), 3), 4)
expect(near(f4, c(.5, 1, 1.5, 1)), "quick and dirty seasonal factors")
season <- rep(c(5, -5, 8, -8), 4)
fit <- winters_fit(100 + 10 * 1:16 + season, 4, "additive", 100, 10, .2, .1, .1)
expect(near(fit$fitted[, "xhat"], (100 + 10 * 1:16 + season)[5:16]), "Winters additive, manual level and slope at period 0")
fit <- winters_fit(100 * rep(c(.8, 1.2, 1.1, .9), 4), 4, "multiplicative", 100, 0, .2, .1, .1)
expect(near(fit$fitted[, "xhat"], (100 * rep(c(.8, 1.2, 1.1, .9), 4))[5:16]), "Winters multiplicative")
e <- error_values(c(100, 200), c(110, 180))
expect(near(e, c(15, 250, 10)), "MAD, MSE and MAPE")
set.seed(1)
sim <- 50 + as.numeric(arima.sim(list(ar = .7), 300))
expect(abs(coef(fit_arima(sim, c(1, 0, 0)))[["ar1"]] - .7) < .12, "AR(1) estimate")
expect(choose_arima_order(cumsum(rnorm(200)) + 100)[2] == 1, "difference order of a random walk")
a <- read_uploaded_series(ex("assignment_2", "demand_series.csv"), "demand_series.csv")
b <- read_uploaded_series(ex("assignment_2", "demand_series.xlsx"), "demand_series.xlsx")
expect(near(a$Seasonal, b$Seasonal) && nrow(a) == 16, "CSV and Excel readers agree")
tmp <- tempfile(fileext = ".csv")
writeLines(c("Period;Demand", "1;10,5", "2;11,5"), tmp)
expect(near(read_uploaded_series(tmp, "x.csv")$Demand, c(10.5, 11.5)), "semicolon CSV with decimal commas")

# ---- Assignment 3: aggregate planning ------------------------------------------
# Densepack data: 6 months, K = 0.14653, 300 workers, 500 units in stock, 600 at the end
dense <- data.frame(Period = month.abb[1:6], Demand = c(1280, 640, 900, 1200, 2000, 1400), WorkingDays = c(20, 24, 18, 26, 22, 15))
K <- 0.14653
cost <- list(hire = 500, fire = 1000, hold = 80, regular = 0, overtime = 0, subcontract = 0, idle = 0)
level <- ap_heuristic_plan(dense, K, 300, 500, 600, "level", whole = TRUE)
expect(all(level$Workers == 411), "constant workforce of 411 workers")
expect(all(level$Ending_Inventory >= 0), "level plan has no shortage")
chase <- ap_heuristic_plan(dense, K, 300, 500, 600, "chase")
expect(near(chase$Ending_Inventory, c(0, 0, 0, 0, 0, 600)), "chase plan ends with zero inventory")
lp0 <- ap_solve_lp(dense, K, 300, 500, 600, cost, 0, 0, TRUE)
expect(near(lp0$objective, calc_plan_costs(lp0$plan, cost)[["TOTAL COST"]], 1e-3), "LP objective equals the cost table")
book <- ap_solve_lp(dense, K, 300, 500, 600, cost, 0, 0, allow_idle = FALSE)
expect(abs(book$objective - 379291.9) < 1, "LP optimum of the Densepack problem without idle time")
for (type in c("chase", "level", "mixed")) {
  expect(calc_plan_costs(ap_heuristic_plan(dense, K, 300, 500, 600, type, 4), cost)[["TOTAL COST"]] >= lp0$objective - 1e-3,
         paste("LP is not worse than the", type, "plan"))
}
# Random plans: no shortage, whole workers, and transportation cost equal to the true optimum
costs <- list(hire = 0, fire = 0, hold = 4, regular = 20, overtime = 30, subcontract = 40)
solved <- 0
for (k in 1:150) {
  n <- sample(2:6, 1)
  d <- data.frame(Period = letters[1:n], Demand = sample(0:2500, n), WorkingDays = sample(15:23, n, TRUE))
  i0 <- sample(0:600, 1); i_n <- sample(0:400, 1); change <- sample(n, 2, TRUE)
  for (whole in c(FALSE, TRUE)) for (type in c("chase", "level", "mixed")) {
    p <- ap_heuristic_plan(d, 5, 15, i0, i_n, type, change, whole)
    if (min(p$Ending_Inventory) < 0 || p$Ending_Inventory[n] < i_n - 1e-6 || (whole && ap_is_fractional(p$Workers))) stop("FAILED: random heuristic plan")
  }
  costs$hold <- sample(1:12, 1)
  z <- try(ap_transport_plan(d, 15, 5, .25, 500, 15, i0, i_n, costs), silent = TRUE)
  if (inherits(z, "try-error")) next
  nw <- ap_transport_plan(d, 15, 5, .25, 500, 15, i0, i_n, costs, "nw_corner")
  unit <- ifelse(is.finite(z$tab$unit), z$tab$unit, 1e6)
  unit[1, n + 1] <- costs$hold * n          # unused starting stock is still held
  best <- lpSolve::lp.transport(unit, "min", rep("=", nrow(unit)), z$tab$supply, rep("=", n + 1), z$tab$demand, integers = NULL)$objval
  if (abs(sum(unit * z$alloc) - best) > 1e-3) stop("FAILED: cheapest cell first is not optimal")
  if (!near(rowSums(nw$alloc), z$tab$supply) || any(nw$alloc[!is.finite(z$tab$unit)] > 0)) stop("FAILED: north-west corner")
  if (min(z$plan$Ending_Inventory, nw$plan$Ending_Inventory) < 0) stop("FAILED: transportation shortage")
  solved <- solved + 1
}
expect(solved > 30, paste("random plans feasible,", solved, "transportation problems match the LP optimum"))
expect(fails(ap_transport_plan(ap_default_plan(), 15, 1, .25, 500, 15, 200, 200, costs)), "transportation reports missing capacity")
z <- disaggregate_plan("Jan", 1000, c("A", "B"), c(400, 100), c(100, 100))
expect(near(z$units, c(667, 333)) && sum(z$units) == 1000, "square-root rule")
expect(z$cost <= z$proportional_cost, "square-root rule lowers the setup cost")
expect(near(calc_k_value("compute", NA, 1500, 15, 20), 5), "K from past data")
expect(near(ap_read_plan(upload(ex("assignment_3", "aggregate_plan.csv")))$Demand[4], 2500) &&
         near(ap_read_plan(upload(ex("assignment_3", "aggregate_plan.xlsx")))$Demand[4], 2500), "plan upload, CSV and Excel")

# ---- Assignment 4: facility layout and location ----------------------------------
flow <- p45_matrix(p45_flow_example(), "Trips", TRUE)
dist4 <- matrix(c(0, 6, 4, 10, 6, 0, 10, 4, 4, 10, 0, 6, 10, 4, 6, 0), 4, dimnames = dimnames(flow))
expect(near(p45_from_to(flow, dist4, 1.5)$total, 2871), "from-to total cost")
m <- matrix(c(9, 6, 5, 2, Inf, 8, 7, 3, 1, Inf, 7, 8), 3, dimnames = list(paste0("M", 1:3), paste0("L", 1:4)))
expect(near(sum(p45_hungarian(m)$Cost), 9), "Hungarian assignment with a dummy machine")
bad <- 0
for (k in 1:100) {                          # compare with lpSolve on random problems
  n <- sample(2:6, 1); r <- sample(n, 1)
  g <- matrix(sample(30, r * n, TRUE), r, n, dimnames = list(1:r, 1:n))
  if (!near(sum(p45_hungarian(g)$Cost), lpSolve::lp.assign(rbind(g, matrix(0, n - r, n)))$objval)) bad <- bad + 1
}
expect(bad == 0, "Hungarian method equals lpSolve on random problems")
xy <- p45_coords(data.frame(LETTERS[1:4], c(0, 6, 0, 6), c(0, 0, 4, 4)), "Departments")
cr <- p45_craft(xy, flow)
expect(near(cr$path[1], 1914) && near(tail(cr$path, 1), 1182), "pairwise exchange")
rating <- p45_rating(data.frame(F = letters[1:4], W = c(35, 25, 15, 25), North = c(80, 70, 90, 75), East = c(70, 85, 80, 90), South = c(85, 65, 75, 80)))
expect(rating$ranking$Site[1] == "East" && near(rating$ranking$Score[1], 80.25), "weighted factor rating")
be <- p45_break_even(data.frame(S = c("North", "East", "South"), Fx = c(30000, 60000, 100000), V = c(18, 11, 8)), 7000)
expect(be$sites$Site[be$best] == "East" && near(min(be$sites$Total), 137000), "break-even")
pts <- p45_points(data.frame(P = LETTERS[1:4], X = c(1, 3, 7, 8), Y = c(2, 8, 6, 1), L = c(20, 30, 35, 15)))
expect(near(pts$gravity, c(4.75, 5.05)), "centre of gravity")
mx <- p45_median(pts$xy[, 1], pts$w, rownames(pts$xy)); my <- p45_median(pts$xy[, 2], pts$w, rownames(pts$xy))
expect(near(c(mx$value, mx$upper, my$value, my$upper), c(3, 7, 6, 6)), "weighted median with an optimal range")
wz <- p45_weiszfeld(pts)
best <- optim(pts$gravity, function(p) sum(pts$w * p45_distance(p, pts$xy, "Euclidean")), control = list(reltol = 1e-14))$value
expect(wz$converged && near(tail(wz$log$Objective, 1), best, 1e-4), "Weiszfeld iterations")

# ---- Assignment 5: inventory planning --------------------------------------------
d <- p45_read_file(upload(ex("assignment_45", "abc_items.csv")))
abc <- p45_abc(d$itemcode, d$annualdemand, d$unitcost)
expect(near(sum(abc$AnnualValue), 1e5) && sum(abc$Class == "A") == 3, "ABC classes")
x <- p45_item("P-101", 12000, "year", 75, 20, 4, FALSE, 35, "day", 250)
p <- p45_policy(x)
expect(near(unlist(p[c("OrderQty", "ReorderPosition", "FullCyclesInLead", "ResidualTrigger")]), c(671, 1680, 2, 338)), "EOQ with a long lead time")
p <- p45_policy(p45_item("M-201", 12000, "year", 75, 20, 4, FALSE, 2, "day", 250, 0, 100, "day"))
expect(near(c(p$OrderQty, p$MaxInventory), c(931, 484.12), 1e-6), "EPQ")
z <- p45_discount(p45_item("P-101", 12000, "year", 75, 20, 20, TRUE, 35, "day", 250), c(1, 500, 1000, 2000), c(20, 19.5, 19.1, 18.9))
expect(z$policy$OrderQty == 2000 && near(z$policy$Total, 231030), "all-units discount")
expect(p45_news("S", 12, 20, 5, 0, 15, mu = 100, sigma = 20)$policy$OrderQty == 87, "newsvendor, normal demand")
expect(p45_news("S", 12, 20, 5, 0, 15, demand = c(60, 80, 100, 120, 140), prob = c(.1, .2, .4, .2, .1))$policy$OrderQty == 85, "newsvendor, discrete demand")
expect(fails(p45_item("M", 12000, "year", 75, 20, 4, FALSE, 0, "day", 250, 0, 40, "day")), "warning for P <= demand rate")
expect(fails(p45_discount(x, c(1, 1000, 500), c(20, 19, 18))), "warning for unordered price breaks")
expect(fails(p45_num("-5", "Demand")) && fails(p45_num("", "Demand")) && fails(p45_num("1,250", "Demand")), "warning for negative, missing or ambiguous numbers")

# ---- Whole application --------------------------------------------------------------
# Every example file of assignment 5 goes through the real module server
lot <- function(server, file, extra = list()) {
  ids <- p45_read_file(upload(ex("assignment_45", file)))$itemcode
  for (item_code in ids) testServer(server, {
    do.call(session$setInputs, c(list(mode = "file", file = upload(ex("assignment_45", file)), row = item_code), extra))
    if (!nzchar(output$report$html) || grepl("p45-warning", output$report$html)) stop("FAILED: ", file, " ", item_code)
  })
  expect(TRUE, paste("example file", file))
}
lot(eoq_server, "eoq_items.csv")
lot(eoq_server, "eoq_items.xlsx")
lot(epq_server, "epq_items.csv")
lot(quantity_discount_server, "discount_items.csv", list(price_mode = "file", prices = upload(ex("assignment_45", "price_breaks.csv"))))
lot(newsvendor_server, "newsvendor_items.csv", list(distribution = "normal"))
lot(newsvendor_server, "newsvendor_items.csv", list(distribution = "discrete", prob_mode = "file", probs = upload(ex("assignment_45", "discrete_demand.csv"))))
source("app.R", local = TRUE)
expect(inherits(ui, "shiny.tag") || inherits(ui, "shiny.tag.list"), "user interface builds")
cat("\nAll", passed, "checks passed.\n")
