# Production Planning

This R Shiny project combines the course assignments in one application:
Forecasting (Assignment 2), Aggregate Planning (Assignment 3), Facility Layout
and Facility Location (Assignment 4) and Inventory Planning (Assignment 5).
All modules are reached from the same navigation bar.

## Run and check

1. Extract the entire project. In RStudio choose **File > New Project > Existing
   Directory** and select this folder, or open your existing project file.
2. If needed, install the packages used by the application.

   ```r
   install.packages(c("shiny", "readxl", "lpSolve"))
   ```

3. From the project root, run the checks in a fresh R session.

   ```r
   source("tests/check.R")
   ```

4. Open `app.R` and click **Run App**, or run `shiny::runApp(".")`. Shiny loads
   the modules in `R/` and serves the local editor and styles from `www/`.
   Keep these folders together. Each method opens with editable sample data.

The checks test the calculations of every module, compare the LP, transportation
and assignment results with lpSolve, read the example files, test invalid inputs
and build the UI. They do not automate the browser.

## Forecasting

Upload `examples/assignment_2/demand_series.csv` (or `.xlsx`) and select a series.
CSV files can use commas, semicolons or tabs, with decimal points or commas.
The error is e = F - D. MAPE skips periods with zero demand.

| Method | Conventions |
| --- | --- |
| Moving average | N is entered, or the best N up to 10 is found. |
| Weighted moving average | Most recent weight first. The search tests 2 to 5 weights in steps of 0.05. |
| Exponential smoothing | The initial level is the intercept of a regression on the first 4 periods, a manual value or the first demand. |
| Seasonal factors | Demand divided by the overall mean, averaged by season. |
| Holt | Level and slope at period 0 come from a regression on the first 6 periods or are entered. |
| Seasonal decomposition | Centred moving averages, seasonal factors and a trend line. |
| Winters | Level and slope at period 0 come from a regression on the first two cycles or are entered. Forecasts start in the second cycle. |
| Box-Jenkins | AR, MA, ARMA and ARIMA with ACF/PACF of the (differenced) series. The order search fixes d first because AIC values are comparable only for the same d. |

## Aggregate planning

Upload `examples/assignment_3/aggregate_plan.csv` (or `.xlsx`) with the columns
Period, Demand and WorkingDays. All three columns can be edited in the app.
Net demand subtracts the starting inventory from the first period and adds the
ending inventory target to the last period.

| Method | Conventions |
| --- | --- |
| Chase | Each period produces its own net demand. |
| Level and mixed | The workforce of a segment is the largest ratio of cumulative net demand to cumulative units per worker, so no period runs short. |
| Whole workers | Workers are rounded up. The surplus is carried forward. The LP is solved again with the rounded workforce. |
| Linear programming | Overtime, idle time and subcontracting can be switched on or off. |
| Transportation | Constant workforce, no backorders. The page reports missing capacity. Cheapest cell first is optimal for this cost structure and is checked against lpSolve. |
| Disaggregation | Share of family j = sqrt(K_j D_j) / sum of sqrt(K D). It minimizes the total setup cost. |

## Facility layout and location

Edit the tables directly, or paste a rectangular block of cells from a spreadsheet
into the first target cell. Paste data rows without spreadsheet headings. Add or
remove rows and columns using the buttons. Reset restores the original example.

| Method | Input and interpretation |
| --- | --- |
| From-to chart | Use matching department names in the same order. Each directed trip contributes trips × distance × rate. The largest positive cells are marked, including ties. |
| Machine assignment | Enter a cost or M for a forbidden assignment. The Hungarian algorithm fills extra locations with zero-cost dummies and reports infeasibility when needed. |
| Pairwise exchange | Enter coordinates and directed flows. The objective uses rectilinear distance. The last set of candidates shows why the method stopped at a local optimum. |
| Weighted factor rating | Add one column per site and use a common score scale. The weights are divided by their sum. |
| Break-even analysis | Use the second tab under Factor Rating & Break-even. The site costs are fixed cost plus variable cost times volume. Negative and noncompetitive crossings are identified. |
| Load-distance | Choose rectilinear or Euclidean distances. The centre of gravity is the load-weighted mean of the coordinates. |
| Single new facility | The weighted median tables show cumulative loads and any interval of optima. Modified Weiszfeld iterations begin at the centre of gravity and handle coincident points. |

## Inventory planning

The examples are in `examples/assignment_45/`. Choose **Upload file** for a CSV,
XLS or XLSX file, with headings in the first row of the first sheet. CSV files
can use commas or semicolons. For single-item methods, choose the desired item
after uploading. Download the selected policy or the full ABC result as CSV.

| Example | Use |
| --- | --- |
| abc_items.csv | Item codes, annual demand and unit cost |
| eoq_items.csv | Purchased items, including a lead time longer than the order cycle |
| epq_items.csv | Manufactured items, with production and demand rates in separate units |
| discount_items.csv | Item data for all-units pricing |
| price_breaks.csv | A separate price schedule for the discount screen |
| newsvendor_items.csv | Cost, price, salvage, penalty, stock and normal demand parameters |
| discrete_demand.csv | A separate probability table for the discrete Newsvendor option |

Use unique item codes. A price or probability file can have an optional
`ItemCode` column to restrict rows to the chosen item. Use whole numbers for
the minimum purchase quantities and the starting inventory. Probabilities are
fractions summing to one. Enter an interest rate of 20 for 20 percent.

### Model conventions

- The ABC class uses the cumulative percentage after adding the current item.
  The default A and B upper limits are 80 and 95 percent, inclusive.
- Use `day`, `week`, `month` or `year`. A year is 52 weeks, 12 months or the
  specified number of working days. Daily rates refer to working days.
- Provide either annual `HoldingCost` per unit or `InterestRate` in percent
  for each item. Leave the other field empty. Rate-based holding cost uses the
  unit price of the relevant tier. Safety stock is an optional fixed buffer.
- Lots, safety stocks and reorder points are rounded up. The annual ordering,
  holding and purchase or production costs use the resulting whole-unit lot.
  Inventory position includes open orders. At exact multiples of the cycle,
  the order due to arrive is counted just before receipt.
- Production requires an annual output rate greater than annual demand.
  Setup lead time measures how early to release a job before production starts.
- All-units pricing starts at quantity 1 (0 is accepted as shorthand). Minimum
  quantities increase and unit prices decrease. Each tier ends just before
  the next tier starts. The last tier is open-ended.
- The Newsvendor target is the critical quantile of one period's demand.
  Negative normal draws are treated as zero. Only the shortfall from initial
  stock is ordered. Expected loss uses overage and underage costs. Expected
  profit values existing stock at its original unit cost.

### Quick checks using the examples

| Screen | Expected result |
| --- | --- |
| Level plan | 19.05 workers cost $253,261.90, 20 whole workers cost $274,100 |
| Linear programming | $245,255.81, with whole workers $245,660 |
| From-to | Total cost $2,871 |
| Machine assignment | Minimum cost $9 and one unused location |
| Pairwise exchange | Score falls from 1,914 to 1,182 |
| Weighted factor rating | East ranks first at 80.25 |
| Break-even | East costs $137,000 at 7,000 units |
| Load-distance | Centre of gravity (4.75, 5.05) |
| Single new facility | Rectilinear optimum has X from 3 to 7 and Y equal to 6 |
| ABC | Annual value $100,000 and three A items |
| EOQ | Order 671 units at position 1,680, with two open lots and 338 units on hand |
| EPQ | Produce 931 units per run, reaching 484.12 units at peak |
| All-units discount | Order 2,000 units at $18.90 for an annual total of $231,030 |
| Newsvendor | Order 87 for normal demand or 85 for the sample discrete demand |

## Deployment

Upload `app.R`, `manifest.json`, `README.md` and the folders `R/`, `www/`,
`examples/` and `tests/` to the root of the repository. Preserve the local Git history. After the checks pass,
refresh the dependency manifest from the project root in RStudio.

```r
rsconnect::writeManifest()
```

The modules use base R, Shiny and readxl. The linear programming module also
uses lpSolve. The shipped manifest retains the supplied package
versions and has an updated file list. Regeneration uses your local R setup.
Commit the updated files, including `www/`, to the branch linked to Posit Connect Cloud.
