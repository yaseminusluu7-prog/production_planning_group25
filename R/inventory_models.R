# Assignment 5: computational functions. Rates and costs are annualized before
# optimization. Lead times and cycle lengths in the model are measured in years.
p45_periods <- function(unit, days) {
  days <- p45_num(days, "Working days per year", positive = TRUE, whole = TRUE)
  p45_check(days <= 366, "Working days per year cannot exceed 366.")
  n <- c(day = days, week = 52, month = 12, year = 1)
  p45_check(length(unit) == 1 && unit %in% names(n), "Choose day, week, month or year as the time unit.")
  unname(n[unit])
}

p45_abc <- function(code, demand, cost, a = 80, b = 95) {
  code <- p45_names(code, "Item codes")
  demand <- p45_num(demand, "Annual demand")
  cost <- p45_num(cost, "Unit costs")
  a <- p45_num(a, "Class A limit", positive = TRUE)
  b <- p45_num(b, "Class B limit", positive = TRUE)
  p45_check(a < b && b < 100, "Choose limits such that 0 < A < B < 100.")
  value <- demand * cost
  p45_check(sum(value) > 0, "At least one item must have a positive annual dollar volume.")
  ix <- order(-value, code)
  share <- 100 * value[ix] / sum(value)
  cumulative <- 100 * cumsum(value[ix]) / sum(value)
  abc <- ifelse(cumulative <= a + 1e-10, "A", ifelse(cumulative <= b + 1e-10, "B", "C"))
  data.frame(ItemCode = code[ix], AnnualDemand = demand[ix], UnitCost = cost[ix],
             AnnualValue = value[ix], SharePct = share, CumulativePct = cumulative, Class = abc)
}

# Remove machine-precision noise at an exact integer before rounding up.
p45_up <- function(x) {
  nearest <- round(x)
  ifelse(abs(x - nearest) <= 8 * .Machine$double.eps * pmax(1, abs(x)), nearest, ceiling(x))
}

p45_item <- function(item, demand, demand_unit, setup, price, holding, by_rate, lead,
                     lead_unit, days, safety = 0, production = NULL, production_unit = "year") {
  id <- p45_names(item, "Item code")
  days <- p45_num(days, "Working days per year", positive = TRUE, whole = TRUE)
  annual <- p45_num(demand, "Demand", positive = TRUE) * p45_periods(demand_unit, days)
  lt <- p45_num(lead, "Lead time") / p45_periods(lead_unit, days)
  k <- p45_num(setup, "Ordering or setup cost", positive = TRUE)
  c0 <- p45_num(price, "Unit cost")
  h0 <- p45_num(holding, if (by_rate) "Annual interest rate" else "Annual holding cost", positive = TRUE)
  if (by_rate) p45_check(c0 > 0, "A positive unit cost is needed to calculate I x c.")
  prod <- Inf
  if (!is.null(production)) {
    prod <- p45_num(production, "Production rate", positive = TRUE) * p45_periods(production_unit, days)
    p45_check(prod > annual, "Production rate P must exceed demand after converting both rates to units per year.")
  }
  list(code = id, D = annual, K = k, price = c0, h0 = h0, rate = by_rate, L = lt,
       days = days, ss = p45_up(p45_num(safety, "Safety stock")), P = prod,
       fraction = 1 - annual / prod)
}

p45_h <- function(x, price) if (x$rate) x$h0 / 100 * price else rep(x$h0, length(price))

p45_cost <- function(x, q, price) {
  ordering <- x$D * x$K / q
  holding <- p45_h(x, price) * (q * x$fraction / 2 + x$ss)
  purchase <- x$D * price
  data.frame(Ordering = ordering, Holding = holding, Relevant = ordering + holding,
             Purchase = purchase, Total = ordering + holding + purchase)
}

# The inventory position includes outstanding lots. The on-hand trigger removes
# full cycles already in the pipeline. At a simultaneous event, check just before receipt.
p45_policy <- function(x, price = x$price, quantity = NULL) {
  h <- p45_h(x, price)
  raw <- sqrt(2 * x$D * x$K / (h * x$fraction))
  q <- if (is.null(quantity)) max(1, p45_up(raw)) else quantity
  cost <- p45_cost(x, q, price)
  cycle <- q / x$D
  demand_lt <- x$D * x$L
  ratio <- demand_lt / q
  pipeline <- floor(ratio + 8 * .Machine$double.eps * max(1, ratio))
  position <- p45_up(demand_lt) + x$ss
  on_hand <- position - pipeline * q
  make <- is.finite(x$P)
  policy <- data.frame(ItemCode = x$code, AnnualDemand = x$D, WorkingDays = x$days,
                       UnitCost = price, AnnualHoldingPerUnit = h, SetupCost = x$K,
                       ContinuousQ = raw, OrderQty = q, OrdersPerYear = x$D / q,
                       CycleDays = cycle * x$days, CycleWeeks = cycle * 52,
                       LeadDays = x$L * x$days, LeadDemand = demand_lt, SafetyStock = x$ss,
                       ReorderPosition = position, FullCyclesInLead = pipeline,
                       ResidualTrigger = on_hand, MaxInventory = q * x$fraction + x$ss,
                       AverageInventory = q * x$fraction / 2 + x$ss, cost)
  if (make) {
    # With gradual production, the release date is measured back from the
    # planned start. The purchase-order pipeline does not describe this cycle.
    policy[c("ReorderPosition", "FullCyclesInLead", "ResidualTrigger")] <- NULL
    policy$AnnualProductionRate <- x$P
    policy$UptimeDays <- q / x$P * x$days
    policy$DowntimeDays <- (cycle - q / x$P) * x$days
  }
  policy
}

# All-units discounts. An interval has an inclusive integer lower bound and
# ends one unit below the next lower bound. Clip each rounded EOQ to its tier.
p45_discount <- function(x, lower, prices) {
  lower <- p45_num(lower, "Minimum quantities", whole = TRUE)
  prices <- p45_num(prices, "Unit prices", positive = TRUE)
  p45_check(length(prices) == length(lower), "Each range needs one price.")
  p45_check(lower[1] %in% c(0, 1), "The first price range must begin at 0 or 1.")
  lower[1] <- 1
  p45_check(all(diff(lower) > 0), "Price breaks must be in strictly increasing quantity order.")
  p45_check(all(diff(prices) < 0), "For an all-units discount, prices must decrease as minimum quantities rise.")
  upper <- c(lower[-1] - 1, Inf)
  raw <- sqrt(2 * x$D * x$K / p45_h(x, prices))
  realizable <- raw >= lower & raw < upper + 1
  q <- pmax(lower, pmin(upper, p45_up(raw)))
  cost <- p45_cost(x, q, prices)
  candidates <- data.frame(MinQty = lower, MaxQty = upper, UnitCost = prices, EOQ = raw,
                           Realizable = ifelse(realizable, "Yes", "No"), Candidate = q, cost)
  choice <- which.min(cost$Total)
  list(tiers = candidates, choice = choice,
       policy = p45_policy(x, prices[choice], q[choice]))
}

# Single-period demand: negative draws of a normal demand are treated as zero.
# Shortage = E[(D-Q)+]. Leftover follows from leftover - shortage = Q - E[D].
p45_news <- function(item, cost, sell, salvage, penalty = 0, initial = 0,
                     mu = NULL, sigma = NULL, demand = NULL, prob = NULL) {
  item <- p45_names(item, "Item code")
  cost <- p45_num(cost, "Unit cost")
  sell <- p45_num(sell, "Selling price")
  salvage <- p45_num(salvage, "Salvage value")
  penalty <- p45_num(penalty, "Lost-customer penalty")
  initial <- p45_num(initial, "Starting inventory", whole = TRUE)
  co <- cost - salvage
  cu <- sell - cost + penalty
  p45_check(co > 0 && cu > 0, "Unit cost must exceed salvage value, and selling price plus penalty must exceed unit cost.")
  ratio <- cu / (co + cu)
  discrete <- !is.null(demand)
  dist <- NULL
  if (discrete) {
    demand <- p45_num(demand, "Discrete demand")
    prob <- p45_num(prob, "Demand probabilities")
    p45_check(length(prob) == length(demand) && abs(sum(prob) - 1) < 1e-6,
              "Enter one probability per demand. Probabilities must add up to 1.")
    ix <- order(demand)
    d <- demand[ix]
    pr <- prob[ix] / sum(prob)
    cumulative <- cumsum(pr)
    cumulative[length(pr)] <- 1
    dist <- data.frame(Demand = d, Probability = pr, Cumulative = cumulative)
    raw <- d[which(cumulative >= ratio - 1e-12)[1]]
    mean_d <- sum(pr * d)
    shortage <- function(q) vapply(q, function(z) sum(pr * pmax(d - z, 0)), numeric(1))
    extent <- max(d)
  } else {
    mu <- p45_num(mu, "Mean demand")
    sigma <- p45_num(sigma, "Demand standard deviation", positive = TRUE)
    raw <- max(0, stats::qnorm(ratio, mu, sigma))
    mean_d <- mu * stats::pnorm(mu / sigma) + sigma * stats::dnorm(mu / sigma)
    shortage <- function(q) {
      z <- (q - mu) / sigma
      pmax(0, sigma * stats::dnorm(z) + (mu - q) * stats::pnorm(z, lower.tail = FALSE))
    }
    extent <- mu + 3.5 * sigma
  }
  target <- p45_up(raw)
  order_now <- max(0, target - initial)
  stock <- initial + order_now
  missing <- shortage(stock)
  left <- max(0, stock - mean_d + missing)
  mismatch <- function(q) {
    lost <- shortage(q)
    co * pmax(0, q - mean_d + lost) + cu * lost
  }
  policy <- data.frame(ItemCode = item, Distribution = if (discrete) "Discrete" else "Normal",
                       UnitCost = cost, SellingPrice = sell, Salvage = salvage, Penalty = penalty,
                       Co = co, Cu = cu, CriticalRatio = ratio, ContinuousOrDiscreteQ = raw,
                       Target = target, StartingInventory = initial, OrderQty = order_now,
                       Available = stock, PurchaseNow = order_now * cost,
                       ExpectedLeftover = left, ExpectedShortage = missing, ExpectedLoss = mismatch(stock),
                       ExpectedProfit = (sell - cost) * mean_d - mismatch(stock))
  list(policy = policy, dist = dist, loss = mismatch, extent = max(1, extent, stock * 1.2))
}
