
# Group 3 – Production Planning

## Members
| Name | GitHub username |
|---|---|
| Elif İrem Atabek | tatabek |
| Sena Tuncer | senatuncer |
| Meltem Derya Çetin | meltemderya |
| Furkan Kaan Dursun | furkankaandursun |

## How to use the app
1. **Start page:** choose the question you want to answer. Each link opens the right tool.
2. **Inputs:** every tool opens with sample data. Change the values or upload your own file. A "?" next to an input explains it.
3. **Run:** nothing is calculated before the Run button is pressed. If you change an input afterwards, the app tells you that the results are out of date.
4. **Results:** a plain sentence with the recommendation, key numbers, charts and tables. The guide in each tab explains the method and all symbols (for example h = holding cost).

## Modules
- Forecasting
  - Stationary Series: Moving Average, Best N (MA), Weighted MA, Simple Exponential Smoothing, Seasonal Factors (Quick and Dirty)
  - Trend Series: Holt's Method
  - Seasonal Series: Seasonal Decomposition (MA), Winters' Method
    (decomposition: classical calculation or the textbook steps of Nahmias, Section 2.9)
  - Box–Jenkins: AR, MA, ARMA, ARIMA (time series plot, ACF/PACF, parameter estimates, forecasts)
  - Starting values of the smoothing methods: a regression line on the first periods (the app shows the line, its equation and the periods used), typed values, or the first demand. "Find the best" always starts from the regression line.
- Aggregate Planning
  - Compare plans: total cost, workers and inventory of all plans side by side
  - Heuristic plans: zero-inventory (chase), constant workforce (level), mixed plan
  - Linear programming: overtime, idle time and subcontracting options
  - Transportation method: north-west corner, optimal solution (cheapest cell first)
  - Disaggregation: Nahmias square-root rule (and demand-share + EOQ option) for product families
- Facility Layout
  - From-to chart: cost matrix (trips x distance x unit cost), row/column totals, largest-cell highlighting
  - Assignment model: Hungarian method with forbidden pairs (M) and automatic dummy machines
  - Pairwise exchange (CRAFT idea): centroid swapping with rectilinear distance and full candidate-exchange tables per iteration
- Facility Location
  - Weighted factor rating and locational break-even analysis (total cost lines, crossover volumes, cheapest site at Q)
  - Load-distance (rectilinear or Euclidean) and centre of gravity
  - Single new facility: rectilinear minisum (weighted median rule with sorted coordinates & cumulative weights) and Euclidean minisum (iterative Weiszfeld started from gravity solution)
- Inventory Planning
  - ABC analysis: annual $ volume, cumulative %, adjustable class limits, Pareto chart
  - EOQ and reorder point: Q*, annual costs, R (also when the lead time is longer than the cycle), policy table for all items
  - Production lot size (EPQ): lot size, uptime, downtime, maximum inventory, annual cost
  - All-units quantity discount: any number of price ranges, realizable EOQs, candidates, cost curves
  - Single period (Newsvendor): critical ratio, normal or discrete demand, starting inventory

Every result table has a "Show / hide columns" menu (R/table_columns.R).
The Run buttons, explanations, result cards and colours used by all modules are in R/app_helpers.R.

## Data
Forecasting: upload a .csv, .xls or .xlsx file with one demand column (e.g. Period, Demand).

Aggregate Planning: upload a .csv, .xls or .xlsx file with the columns Period, Demand and Working days
(a sample file can be downloaded inside the module). Period names can be edited in the app.

Facility Layout & Facility Location (under the Facility menu): interactive editable tables with pre-loaded sample data.

Inventory Planning: upload a .csv, .xls or .xlsx item list with the columns Item code, Annual demand and Unit cost.
Optional columns: Order cost, Holding cost or Interest rate (%), Lead time (days), Production rate, Selling price, Salvage value.
An interest rate of 25% can be written as 25, 25% or 0.25.
The single-item tabs also accept manual input.

## Packages
shiny, readxl, forecast, lpSolve (no additional packages are required for Facility Layout, Facility Location or Inventory Planning).
Run `rsconnect::writeManifest()` if packages change before deploying.

## Live app
(https://01a2829a-7344-8582-f241-29c3559e0d1b.share.connect.posit.cloud/)
