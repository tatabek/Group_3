
# Group 3 – Production Planning

## Members
| Name | GitHub username |

| Elif İrem Atabek | tatabek |
| Sena Tuncer | senatuncer |
| Meltem Derya Çetin | meltemderya |
| Furkan Kaan - | kullanici4 |

## Modules
- Forecasting
  - Stationary Series: Moving Average, Best N (MA), Weighted MA, Simple Exponential Smoothing, Seasonal Factors (Quick and Dirty)
  - Trend Series: Holt's Method
  - Seasonal Series: Seasonal Decomposition (MA), Winters' Method
  - Box–Jenkins: AR, MA, ARMA, ARIMA (time series plot, ACF/PACF, parameter estimates, forecasts)
- Aggregate Planning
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

## Data
Forecasting: upload a .csv, .xls or .xlsx file with one demand column (e.g. Period, Demand).

Aggregate Planning: upload a .csv, .xls or .xlsx file with the columns Period, Demand and Working days
(a sample file can be downloaded inside the module). Period names can be edited in the app.

Facility Layout & Facility Location (under the Facility menu): interactive editable tables with pre-loaded sample data.

## Packages
shiny, readxl, forecast, lpSolve (no additional packages are required for Facility Layout or Facility Location).
Run `rsconnect::writeManifest()` if packages change before deploying.

## Live app
(Connect Cloud link)
