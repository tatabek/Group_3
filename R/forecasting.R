# ============================================================
# FORECASTING (one file for the whole Forecasting module)
# File location: R/forecasting.R
# Functions used by app.R: forecasting_ui and forecasting_server
#
# CONTENTS
#   1. Shared helpers      symbols, sample data, csv/xlsx input, starting values, result block
#                          (labels, guide cards and the Run button are in R/app_helpers.R)
#   2. Stationary Series   Moving Average, Best N (MA), Weighted Moving Average,
#                          Simple Exponential Smoothing, Seasonal Factors (quick and dirty)
#   3. Trend Series        Holt's Method
#   4. Seasonal Series     Seasonal Decomposition (MA), Winters' Method
#   5. Box-Jenkins         AR, MA, ARMA, ARIMA
#   6. Main menu           forecasting_ui and forecasting_server
# ============================================================
library(shiny)
library(readxl)

# ############################################################
# 1. SHARED HELPERS
# ############################################################

# ---------- Look and feel ----------
fc_banner <- function(title, subtitle) {
  div(class = "fc-banner", h2(title), p(subtitle))
}

fc_css <- tags$style(HTML("
  .fc-banner{background:linear-gradient(120deg,#0f766e,#14b8a6);color:#fff;padding:18px 24px;
             border-radius:12px;margin:14px 0 16px 0;}
  .fc-banner h2{margin:0 0 4px 0;font-size:24px;font-weight:700;}
  .fc-banner p{margin:0;opacity:.92;}
"))

# ---------- Symbols explained in the guide cards ----------
fc_sym <- list(
  F     = c("F", "Forecast", "the demand we expect in a period"),
  D     = c("D", "Actual demand", "what was really sold or used in a period"),
  N     = c("N", "Number of periods", "how many past periods are averaged. Small N reacts quickly, large N is smoother"),
  w     = c("w", "Weight", "how important a past period is. All weights add up to 1"),
  alpha = c("\u03b1", "Alpha, level constant", "0 to 1. A high value follows the latest demand, a low value gives a calm forecast"),
  beta  = c("\u03b2", "Beta, trend constant", "0 to 1. How quickly the estimated growth per period is updated"),
  gamma = c("\u03b3", "Gamma, seasonal constant", "0 to 1. How quickly the seasonal factors are updated"),
  S0    = c("S\u2080", "Starting level", "the level of demand just before the first period (period 0)"),
  G0    = c("G\u2080", "Starting slope", "the growth of demand per period at the start"),
  L     = c("L", "Season length", "periods until the pattern repeats: 12 for months, 4 for quarters"),
  c     = c("c", "Seasonal factor", "1.20 means 20% above an average period, 0.80 means 20% below"),
  MAD   = c("MAD", "Mean absolute deviation", "the average miss of the forecast, in units"),
  MSE   = c("MSE", "Mean squared error", "the average squared miss. Large misses count much more"),
  MAPE  = c("MAPE", "Mean absolute % error", "the average miss as a percentage of demand")
)
fc_symbols <- function(...) unname(fc_sym[c(..., "MAD", "MSE", "MAPE")])


# ---------- Shared helpers ----------

# Picks the column whose name contains "demand"; otherwise the last numeric column
fc_pick_demand_col <- function(cols) {
  i <- grep("demand", to_lower(cols))
  if (length(i)) cols[i[1]] else cols[length(cols)]
}

# Sample data 1: 24 periods, no trend, no seasonality
fc_sample_demand <- data.frame(
  Period = 1:24,
  Demand = c(240, 231, 220, 245, 238, 191, 185, 186, 216, 221, 235, 242,
             252, 255, 257, 252, 262, 256, 235, 227, 250, 225, 249, 287)
)

# Sample data 1b: 24 periods with an upward linear trend and no seasonality
# (used by Holt's double exponential smoothing)
fc_sample_trend <- data.frame(
  Period = 1:24,
  Demand = c(108, 114, 121, 125, 134, 139, 148, 152, 161, 169, 173, 182,
             190, 196, 205, 211, 218, 227, 233, 242, 249, 258, 265, 274)
)

# Sample data 2: 36 months with an upward trend and a yearly seasonal pattern
# (used by the trend methods and ARIMA)
fc_sample_seasonal <- data.frame(
  Period = 1:36,
  Demand = c(171, 182, 196, 209, 219, 240, 261, 255, 238, 221, 211, 201,
             191, 210, 228, 242, 248, 267, 288, 286, 266, 250, 239, 224,
             224, 235, 251, 277, 288, 313, 325, 319, 295, 279, 267, 253)
)

# Sample data 3: 36 months with a yearly seasonal pattern and NO trend
# (used by the stationary-series seasonal methods)
fc_sample_seasonal_flat <- data.frame(
  Period = 1:36,
  Demand = c(155, 172, 188, 198, 207, 228, 242, 236, 205, 189, 189, 186,
             166, 174, 184, 199, 222, 227, 237, 227, 210, 195, 185, 184,
             161, 173, 188, 201, 205, 231, 234, 231, 204, 194, 183, 185)
)

# Sample data 4: stationary ARMA-type series, 60 observations (AR, MA and ARMA modules)
fc_sample_arma <- data.frame(
  Period = 1:60,
  Demand = c(
    88.5, 87.3, 88.4, 93.4, 90.3, 83.6, 91.5, 98.0, 103.5, 102.9,
    103.0, 96.3, 94.8, 99.4, 92.5, 91.8, 89.1, 89.9, 91.4, 98.8,
    99.2, 100.3, 102.2, 99.9, 96.9, 98.9, 96.5, 96.5, 99.9, 108.6,
    103.5, 100.7, 102.0, 104.4, 106.3, 112.5, 108.4, 101.1, 96.8, 93.0,
    91.4, 88.0, 94.1, 96.9, 101.8, 102.5, 107.8, 110.7, 109.9, 107.5,
    111.4, 108.9, 97.2, 98.0, 101.9, 93.4, 97.2, 95.3, 96.4, 98.6
  )
)

# Sample data 5: random walk with drift, 60 observations (ARIMA module)
fc_sample_arima <- data.frame(
  Period = 1:60,
  Demand = c(
    110.6, 107.4, 106.1, 105.9, 103.6, 101.3, 105.8, 106.8, 108.9, 119.2,
    122.1, 134.5, 145.1, 147.9, 157.0, 160.3, 158.3, 158.5, 160.0, 165.5,
    170.3, 174.6, 181.4, 177.3, 183.9, 186.1, 190.6, 194.5, 192.1, 192.5,
    190.5, 194.9, 196.8, 198.0, 197.8, 197.1, 202.6, 199.6, 200.6, 203.3,
    209.7, 208.4, 208.8, 205.0, 205.0, 204.8, 211.8, 215.6, 217.5, 222.7,
    223.2, 224.7, 227.6, 236.0, 240.4, 243.8, 239.0, 241.8, 243.9, 241.8
  )
)

# MAD, MSE and MAPE of forecasts f against demand d (periods where f exists)
fc_errors <- function(d, f) {
  idx <- which(!is.na(f) & !is.na(d))
  e   <- f[idx] - d[idx]                       # e = F - D
  nz  <- d[idx] != 0
  list(values  = c(MAD  = mean(abs(e)),
                   MSE  = mean(e^2),
                   MAPE = mean(abs(e[nz] / d[idx][nz])) * 100),
       periods = paste0(min(idx), "\u2013", max(idx)))
}

# ---------- Initial values for the exponential smoothing methods ----------
# Smoothing needs a level (and a slope) to start from.
# "Find the best" mode: the app sets them with a regression line, the user is not asked.
# "I will choose" mode: the user can choose how they are obtained:
#   "regression": the app fits a straight line to the first periods (shown in the results)
#   "manual"    : the user types the values
#   "simple"    : first demand (and first difference)
fc_init_ui <- function(ns, slope = TRUE, n_label = TRUE) {
  what <- if (slope) "starting level and slope" else "starting level"
  choices <- c("Fit a regression line to the first periods" = "regression", "I will enter them" = "manual")
  if (!slope) names(choices)[2] <- "I will enter it"
  choices[if (slope) "Use the first demand and the first difference" else "Use the first demand"] <- "simple"
  mode <- sprintf("input['%s']", ns("mode"))
  tagList(
    conditionalPanel(
      condition = sprintf("%s == 'manual'", mode),
      radioButtons(ns("init"), lab(paste0("Where should the ", what, " come from?"),
                                   paste0("The first forecast needs a value to start from. The regression line is drawn in the results, so you can see where the ", what, " comes from.")),
                   choices = choices),
      if (n_label) conditionalPanel(
        condition = sprintf("input['%s'] == 'regression'", ns("init")),
        numericInput(ns("init_n"), lab("Periods used for the regression line", "The line is fitted to this many periods at the beginning of the data, at least 3."),
                     value = 12, min = 3, step = 1)
      ),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'manual'", ns("init")),
        numericInput(ns("init_level"), lab("Starting level (S\u2080)", "The level of demand just before the first period."), value = 200),
        if (slope) numericInput(ns("init_slope"), lab("Starting slope (G\u2080)", "How much demand grows per period at the start. Use a negative number if it falls."), value = 0)
      )
    ),
    conditionalPanel(
      condition = sprintf("%s == 'auto'", mode),
      helpText(paste0("Nothing else to choose: the app also sets the ", what, " with a regression line and shows the line in the results.")))
  )
}

# Returns list(level, slope, start): the state at time `start` (0 = before the first period).
# kind = "es" (level only) or "holt" (level and slope)
fc_init_values <- function(d, method = "regression", n0 = 12, level = 0, slope = 0, kind = "es") {
  T <- length(d)
  if (method == "manual") return(list(level = level, slope = slope, start = 0L, method = method))
  if (method == "regression") {
    line <- fc_regression_line(d, min(max(as.integer(n0), 3L), T))
    return(list(level = line$a, slope = line$b, start = 0L, method = method, line = line))
  }
  if (kind == "es") list(level = d[1], slope = 0, start = 1L, method = method)
  else list(level = d[2], slope = d[2] - d[1], start = 2L, method = method)
}

# Straight line y = a + b * t fitted to the first m periods
fc_regression_line <- function(y, m) {
  co <- coef(lm(y ~ t, data = data.frame(y = y[1:m], t = 1:m)))
  list(a = unname(co[1]), b = unname(co[2]), m = m)
}

# Chart of the starting values. y: the series they belong to; init: list(level, slope, start, method, line)
fc_plot_init <- function(y, init, slope = TRUE, ylab = "Demand") {
  T <- length(y); ln <- init$line
  used <- if (is.null(ln)) integer(0) else seq_len(ln$m)
  yl <- range(c(y, init$level, if (!is.null(ln)) ln$a + ln$b * c(0, ln$m)))
  plot(NA, xlim = c(0, T), ylim = yl + c(-0.05, 0.22) * diff(yl), xlab = "Period (0 = just before the first period)", ylab = ylab,
       main = if (is.null(ln)) "Starting value" else paste("Regression line fitted to periods 1 to", ln$m))
  if (!is.null(ln)) rect(0.5, par("usr")[3], ln$m + 0.5, par("usr")[4], col = "#f5f3ff", border = NA)
  grid(); box()
  lines(seq_len(T), y, type = "b", pch = 16, col = "grey55")
  if (!is.null(ln)) {
    points(used, y[used], pch = 16, col = "#0f766e", cex = 1.2)
    lines(c(0, ln$m), ln$a + ln$b * c(0, ln$m), col = "#7c3aed", lwd = 4)
  } else if (slope) {
    e <- min(T, init$start + 6)
    lines(c(init$start, e), init$level + init$slope * c(0, e - init$start), col = "#7c3aed", lwd = 3, lty = 2)
  }
  points(init$start, init$level, pch = 23, bg = "#f59e0b", col = "#78350f", cex = 2.2, xpd = NA)
  legend("topleft", bty = "n", ncol = 2, pch = c(16, if (!is.null(ln)) c(16, NA) else if (slope) NA, 23),
         lty = c(1, if (!is.null(ln)) c(NA, 1) else if (slope) 2, NA), lwd = c(1, if (!is.null(ln)) c(NA, 4) else if (slope) 3, NA),
         col = c("grey55", if (!is.null(ln)) c("#0f766e", "#7c3aed") else if (slope) "#7c3aed", "#78350f"), pt.bg = "#f59e0b",
         legend = c(ylab, if (!is.null(ln)) c("Periods used for the line", "Regression line") else if (slope) "Starting slope",
                    paste("Starting level =", round(init$level, 2))))
}

# The same in words, with the equation of the line
fc_init_text <- function(init, slope = TRUE, what = "demand") {
  if (is.null(init$line)) {
    from <- if (init$method == "manual") "you entered" else paste("taken from the first", what)
    return(p(sprintf("Starting level = %s%s (%s).", round(init$level, 2),
                     if (slope) paste(", starting slope =", round(init$slope, 3)) else "", from)))
  }
  ln <- init$line
  tagList(
    p(strong(sprintf("Regression line: %s = %s %s %s x period", what, round(ln$a, 2), if (ln$b < 0) "\u2013" else "+", abs(round(ln$b, 3))))),
    p(sprintf("At period 0 the line is at %s. This is the starting level.", round(ln$a, 2)),
      if (slope) sprintf("The line rises by %s per period. This is the starting slope.", round(ln$b, 3))
      else "This method has no trend, so only the level is used, not the slope of the line."))
}

# Chart + text, used by every method with starting values. r()$start_y: the series, r()$init: the values
fc_init_out_ui <- function(ns) tagList(h4("Where the forecast starts"), plotOutput(ns("init_plot"), height = "330px"), uiOutput(ns("init_text")))
fc_init_out_server <- function(output, r, slope = TRUE, what = "demand") {
  ylab <- paste0(toupper(substr(what, 1, 1)), substring(what, 2))
  output$init_plot <- renderPlot(fc_plot_init(r()$start_y, r()$init, slope, ylab))
  output$init_text <- renderUI(fc_init_text(r()$init, slope, what))
}

# Number of periods to forecast: a whole number of at least 1
fc_h <- function(h) {
  validate(need(h >= 1 && h <= 120, "The number of periods to forecast must be between 1 and 120."))
  as.integer(h)
}

# Multiplicative seasonal methods divide by the seasonal factors, so these may not be zero
fc_check_season <- function(d, L, type = "multiplicative") {
  if (type != "multiplicative") return(invisible(NULL))
  tot <- tapply(d, (seq_along(d) - 1) %% L, sum)
  validate(need(all(d >= 0) && all(tot > 0),
                "A multiplicative seasonal pattern needs non-negative demand and at least one positive value in every season."))
}

# Reads how the starting values are obtained. In "Find the best" mode this is always the regression line.
fc_init_spec <- function(input) {
  if (input$mode == "auto") return(list(method = "regression", n0 = 12, level = 0, slope = 0))
  if (input$init == "manual") {
    validate(need(!is.na(input$init_level), "Please enter the starting level."),
             need(is.null(input$init_slope) || !is.na(input$init_slope), "Please enter the starting slope."))
  }
  if (input$init == "regression" && !is.null(input$init_n)) {
    validate(need(!is.na(input$init_n) && input$init_n >= 3, "The regression line needs at least 3 periods."))
  }
  list(method = input$init, n0 = if (is.null(input$init_n)) 12 else input$init_n, level = input$init_level,
       slope = if (is.null(input$init_slope)) 0 else input$init_slope)
}

# ---------- Data input (sample data or an uploaded .csv / .xlsx file) ----------
fc_data_ui <- function(ns) {
  tagList(
    step_h(1, "Your data"),
    radioButtons(ns("source"), lab("Demand history", "One row per period, oldest first. The file needs one column with the demand of each period."),
                 choices = c("Use the sample data" = "sample",
                             "Upload my own file (.csv / .xlsx)" = "upload")),
    conditionalPanel(
      condition = sprintf("input['%s'] == 'upload'", ns("source")),
      fileInput(ns("file"), NULL, accept = c(".csv", ".xlsx", ".xls"))
    ),
    uiOutput(ns("column_ui")),
    div(style = "margin-bottom:14px;", downloadLink(ns("sample_csv"), "Download the sample file to see the format"))
  )
}

# Call inside moduleServer(). Returns a reactive with the demand vector.
fc_data_server <- function(input, output, session, sample_df, min_obs = 4) {
  raw <- reactive({
    if (input$source == "sample") return(sample_df)
    validate(need(input$file, "Choose your file first, or use the sample data."))
    df <- tryCatch({
      if (grepl("\\.xlsx?$", to_lower(input$file$name))) {
        as.data.frame(read_excel(input$file$datapath))
      } else {
        x <- read.csv(input$file$datapath)
        if (ncol(x) == 1) {                                     # ; separated files (decimal comma)
          x2 <- read.csv2(input$file$datapath)
          if (ncol(x2) > 1 || !is.numeric(x[[1]])) x <- x2
        }
        x
      }
    }, error = function(e) NULL)
    validate(need(!is.null(df), "The file could not be read. Please upload a .csv, .xls or .xlsx file."))
    validate(need(any(vapply(df, is.numeric, logical(1))),
                  "The file has no column with numbers. Check that the demand column contains only numbers."))
    df
  })
  output$column_ui <- renderUI({
    v <- raw()
    cols <- names(v)[sapply(v, is.numeric)]
    selectInput(session$ns("column"), lab("Column with the demand", "The column of your file that contains the demand of each period."), choices = cols,
                selected = fc_pick_demand_col(cols))
  })
  output$sample_csv <- downloadHandler(
    filename = function() "sample_demand.csv",
    content  = function(file) write.csv(sample_df, file, row.names = FALSE)
  )
  reactive({
    v <- raw()
    # until the column field of a new file has arrived, use the column that it will show
    column <- if (isTRUE(input$column %in% names(v))) input$column
              else fc_pick_demand_col(names(v)[vapply(v, is.numeric, logical(1))])
    d <- as.numeric(v[[column]])
    while (length(d) > 0 && is.na(d[length(d)])) d <- d[-length(d)]        # empty rows at the end
    miss <- which(is.na(d))
    # a gap may not simply be skipped: it would shift every later period (and its season)
    validate(need(length(miss) == 0, paste0("Demand is missing in row ", paste(miss, collapse = ", "),
                                            " of the data. Please fill it in; every period needs a value.")))
    validate(need(length(d) >= min_obs,
                  paste("At least", min_obs, "periods of data are required.")))
    d
  })
}

# ---------- Standard result block ----------
# Recommendation, key numbers, chart, starting values (init = TRUE), accuracy and table.
fc_result_ui <- function(ns, init = FALSE, extra = NULL) {
  tagList(
    uiOutput(ns("answer")), uiOutput(ns("cards")),
    plotOutput(ns("plot")),
    if (init) fc_init_out_ui(ns),
    extra,
    h4("How accurate was the method in the past?"),
    tableOutput(ns("error_table")),
    h4("Forecasts by period"),
    downloadButton(ns("download"), "Download the forecasts (.csv)", class = "btn-sm"), br(), br(),
    tableOutput(ns("forecast_table"))
  )
}

# r: eventReactive with a list: d (demand), fitted (length T, NA allowed), future, method (name),
# cards (named values), and optionally from (first period of the error measures) and line (regression line)
fc_result_server <- function(output, r) {
  err <- reactive({
    x <- r(); f <- x$fitted
    if (!is.null(x$from)) f[seq_len(x$from - 1)] <- NA
    fc_errors(x$d, f)
  })
  tab <- reactive({
    x <- r(); h <- length(x$future)
    data.frame(Period = seq_len(length(x$d) + h),
               `Demand (D)` = c(round(x$d, 2), rep(NA, h)),
               `Forecast (F)` = round(c(x$fitted, x$future), 2),
               `Error (e = F - D)` = round(c(x$fitted - x$d, rep(NA, h)), 2), check.names = FALSE)
  })
  output$answer <- renderUI({
    x <- r(); e <- err()$values
    answer(sprintf("Plan for about %s units in period %d.", format(round(x$future[1], 1), big.mark = ","), length(x$d) + 1),
           sprintf("Method: %s. In the past its forecasts missed the demand by %s units (%s%%) on average.",
                   x$method, round(e[["MAD"]], 1), round(e[["MAPE"]], 1)))
  })
  output$cards <- renderUI({
    x <- r(); e <- err()$values
    kpis(c("Forecast, next period" = as.character(round(x$future[1], 2)), x$cards,
           "Average miss (MAD)" = as.character(round(e[["MAD"]], 2)), "Average miss in % (MAPE)" = paste0(round(e[["MAPE"]], 2), "%")))
  })
  output$plot <- renderPlot({
    x <- r(); d <- x$d; f <- x$fitted; u <- x$future; T <- length(d); h <- length(u); ln <- x$line
    yl <- range(c(d, f, u, if (!is.null(ln)) ln$a), na.rm = TRUE)
    plot(1:T, d, type = "b", pch = 16, col = "grey30", xlim = c(if (is.null(ln)) 1 else 0, T + h),
         ylim = yl + c(0, 0.2) * diff(yl), xlab = "Period", ylab = "Demand", main = "Actual demand and forecast")
    if (!is.null(ln)) lines(c(0, ln$m), ln$a + ln$b * c(0, ln$m), col = "#7c3aed", lwd = 3)
    lines(1:T, f, type = "b", pch = 17, lty = 2, col = "#0f766e")
    lines(c(T, T + seq_len(h)), c(d[T], u), type = "b", pch = 17, lty = 3, col = "#f59e0b")
    legend("topleft", bty = "n", ncol = 2, pch = c(16, 17, 17, if (!is.null(ln)) NA), lty = c(1, 2, 3, if (!is.null(ln)) 1),
           lwd = c(1, 1, 1, if (!is.null(ln)) 3), col = c("grey30", "#0f766e", "#f59e0b", if (!is.null(ln)) "#7c3aed"),
           legend = c("Actual demand", "Forecast", "Future forecast", if (!is.null(ln)) "Regression line (starting values)"))
  })
  output$error_table <- renderTable(fc_error_table(err()))
  output$forecast_table <- renderTable(tab(), na = "")
  output$download <- downloadHandler(filename = function() "forecasts.csv",
                                     content = function(file) write.csv(tab(), file, row.names = FALSE, na = ""))
}

# Error measures with their meaning
fc_error_table <- function(e) {
  data.frame(Measure = c("MAD", "MSE", "MAPE (%)"), Value = round(unname(e$values), 2),
             Meaning = c("average miss, in units", "average squared miss, large misses count more", "average miss, in % of the demand"),
             `Periods evaluated` = e$periods, check.names = FALSE)
}

# "Choose by yourself or let the app search" buttons and the error measure used in the search
fc_mode_ui <- function(ns, question, manual, auto, help) {
  radioButtons(ns("mode"), lab(question, help), choices = setNames(c("manual", "auto"), c(manual, auto)))
}
fc_criterion_ui <- function(ns) {
  selectInput(ns("criterion"), lab("Best means the smallest", "The app tries many values and keeps the one with the smallest error of this type."),
              choices = criteria_choices)
}
fc_when <- function(ns, value, ...) conditionalPanel(condition = sprintf("input['%s'] == '%s'", ns("mode"), value), ...)
fc_alpha_ui <- function(ns, value = 0.3) {
  sliderInput(ns("alpha"), lab("Alpha (\u03b1): how fast the level reacts", "Near 1: the forecast follows the latest demand. Near 0: it changes slowly and ignores random jumps. 0.1 to 0.3 is common."),
              min = 0.01, max = 0.99, value = value, step = 0.01)
}
fc_season_ui <- function(ns) {
  numericInput(ns("L"), lab("Season length (L)", "After how many periods does the pattern repeat? 12 for monthly data, 4 for quarterly data, 7 for daily data with a weekly pattern."),
               value = 12, min = 2, step = 1)
}
fc_horizon_ui <- function(ns, id = "h", value = 12, max = 36) {
  numericInput(ns(id), lab("How many periods ahead?", "The number of future periods to forecast."), value = value, min = 1, max = max, step = 1)
}
fc_season_ok <- function(L, d) {
  validate(need(!is.na(L) && L >= 2 && length(d) >= 2 * L,
                "At least two full seasons of data are needed (number of periods at least 2 x season length)."))
  as.integer(L)
}


# ############################################################
# 2. STATIONARY SERIES
# ############################################################

# ============================================================
# MOVING AVERAGE
# ============================================================
# ---------- Helper functions ----------



# d: demand vector, n: number of past periods to average
# Returns a forecast vector of length(d) + 1
# (the last element is the next-period forecast)
fc_ma_forecast <- function(d, n) {
  T <- length(d)
  f <- rep(NA_real_, T + 1)
  for (t in (n + 1):(T + 1)) {
    f[t] <- mean(d[(t - n):(t - 1)])
  }
  f
}

# Error measures over periods start ... T (defaults to n+1 ... T)
fc_ma_errors <- function(d, f, n, start = n + 1) {
  T   <- length(d)
  idx <- start:T
  e   <- f[idx] - d[idx]                    # e = F - D
  nz  <- d[idx] != 0                        # avoid division by zero in MAPE
  list(
    MAD  = mean(abs(e)),
    MSE  = mean(e^2),
    MAPE = mean(abs(e[nz] / d[idx][nz])) * 100,
    periods = paste0(start, "\u2013", T)
  )
}

# Tries N = 1 ... nmax over the SAME common periods (nmax+1 ... T) for a fair comparison
fc_ma_simulation <- function(d, nmax = 10) {
  nmax <- min(as.integer(nmax), length(d) - 2)
  res <- lapply(1:nmax, function(n) {
    h <- fc_ma_errors(d, fc_ma_forecast(d, n), n, start = nmax + 1)
    data.frame(N = n, MAD = h$MAD, MSE = h$MSE, MAPE = h$MAPE)
  })
  do.call(rbind, res)
}

# ---------- User interface ----------
fc_moving_average_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      fc_mode_ui(ns, "How many past periods should be averaged?", "I will choose N", "Find the best N",
                 "N is the number of past periods in the average. A small N reacts quickly to changes, a large N gives a smoother forecast."),
      fc_when(ns, "manual", numericInput(ns("n"), lab("Number of past periods (N)", "For example 3: the forecast is the average of the last 3 periods."), value = 3, min = 1, step = 1)),
      fc_when(ns, "auto",
              numericInput(ns("nmax"), lab("Largest N to try", "The app tries N = 1, 2, ... up to this number."), value = 10, min = 2, step = 1),
              fc_criterion_ui(ns)),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("How much demand should we expect next period, if it stays around the same level?",
                "The forecast is the simple average of the last N periods. Use it when demand has no clear growth and no season.",
                list("Use the sample data or upload your demand history.", "Choose N yourself, or let the app find the N that worked best in the past.", "Press Run."),
                fc_symbols("N", "F", "D")),
      fc_result_ui(ns, extra = conditionalPanel(sprintf("output['%s']", ns("searched")),
                                                h4(textOutput(ns("sim_title"))), tableOutput(ns("sim_table"))))))
  )
}

# ---------- Server ----------
fc_moving_average_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- fc_data_server(input, output, session, fc_sample_demand)
    
    r <- eventReactive(input$run, {
      d <- demand(); T <- length(d)
      if (input$mode == "auto") {
        req(input$nmax); nm <- as.integer(input$nmax)
        validate(need(nm >= 2 && nm <= T - 2, "Largest N must be between 2 and (number of periods - 2)."))
        sim <- fc_ma_simulation(d, nm)
        n <- sim$N[which.min(sim[[input$criterion]])]; from <- nm + 1         # the same periods for every N
      } else {
        req(input$n)
        validate(need(input$n >= 1 && input$n < T, "N must be between 1 and (number of periods - 1)."))
        n <- as.integer(input$n); sim <- NULL; from <- n + 1
      }
      f <- fc_ma_forecast(d, n)
      list(d = d, fitted = f[1:T], future = f[T + 1], from = from, n = n, sim = sim,
           method = paste0("average of the last ", n, if (n == 1) " period" else " periods"),
           cards = c("Periods averaged (N)" = as.character(n)))
    })
    run_server(input, output, r)
    fc_result_server(output, r)
    
    output$searched <- reactive(!is.null(r()$sim))
    outputOptions(output, "searched", suspendWhenHidden = FALSE)
    output$sim_title <- renderText({
      req(r()$sim)
      paste0("Comparison of N = 1 to ", nrow(r()$sim), " (periods ", r()$from, "\u2013", length(r()$d), ")")
    })
    output$sim_table <- renderTable({
      sim <- r()$sim; req(sim)
      sim[, -1] <- round(sim[, -1], 2)
      sim$Best <- ifelse(sim$N == r()$n, "<-- best", "")
      sim
    })
  })
}

# ============================================================
# BEST N FOR MOVING AVERAGE (normal method or with simulation)
# ============================================================


# Fast MAD / MSE / MAPE for N = 1 ... nmax over the SAME periods (nmax+1 ... T)
fc_ma_errors_fast <- function(d, nmax = 10) {
  T  <- length(d)
  cs <- c(0, cumsum(d))
  out <- matrix(NA_real_, nmax, 3, dimnames = list(NULL, c("MAD", "MSE", "MAPE")))
  t  <- (nmax + 1):T
  nz <- d[t] != 0
  for (n in 1:nmax) {
    f  <- (cs[t] - cs[t - n]) / n          # mean of the previous n demands
    e  <- f - d[t]
    out[n, ] <- c(mean(abs(e)), mean(e^2), mean(abs(e[nz] / d[t][nz])) * 100)
  }
  data.frame(N = 1:nmax, out)
}

# One simulated series: keeps the overall pattern of the data (smooth curve)
# and replaces the random noise by noise resampled from the data's own residuals.
fc_simulate_series <- function(d) {
  T      <- length(d)
  smooth <- lowess(seq_len(T), d, f = 0.4)$y
  pmax(smooth + sample(d - smooth, T, replace = TRUE), 0)
}

# method: "normal" or "simulation"; criterion: "MSE", "MAPE" or "MAD"
fc_best_n_analysis <- function(d, method = "normal", nsim = 500, criterion = "MSE",
                               seed = 123, nmax = 10) {
  nmax <- min(nmax, length(d) - 2)
  if (method == "normal") {
    tab <- fc_ma_errors_fast(d, nmax)
    share <- NULL
  } else {
    set.seed(seed)
    total <- matrix(0, nmax, 3)
    wins  <- numeric(nmax)
    for (i in seq_len(nsim)) {
      e <- fc_ma_errors_fast(fc_simulate_series(d), nmax)
      total <- total + as.matrix(e[, c("MAD", "MSE", "MAPE")])
      wins[which.min(e[[criterion]])] <- wins[which.min(e[[criterion]])] + 1
    }
    tab <- data.frame(N = 1:nmax, total / nsim)
    colnames(tab) <- c("N", "MAD", "MSE", "MAPE")
    share <- 100 * wins / nsim
  }
  best <- tab$N[which.min(tab[[criterion]])]
  list(d = d, table = tab, best_n = best, share = share, criterion = criterion,
       method = method, nsim = nsim,
       next_forecast = mean(tail(d, best)))
}

fc_best_n_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      radioButtons(ns("method"), lab("How should the values of N be compared?", "Your data only: tests every N on the demand history. With simulation: also tests them on many artificial histories with the same pattern but different random ups and downs, so the result does not depend on luck."),
                   choices = c("On your data only" = "normal", "With simulation" = "simulation")),
      conditionalPanel(
        condition = sprintf("input['%s'] == 'simulation'", ns("method")),
        sliderInput(ns("nsim"), lab("Number of simulated histories", "More histories give a more reliable answer but take longer."), min = 100, max = 2000,
                    value = 500, step = 100),
        numericInput(ns("seed"), lab("Random seed", "Any number. The same seed always gives the same result."), value = 123)
      ),
      fc_criterion_ui(ns),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("How many past periods should our moving average use?",
                "Compares N = 1 to 10 in detail. With simulation you also see how often each N was the best, so you know how sure the choice is.",
                list("Use the sample data or upload your demand history.", "Choose how to compare and which error should be smallest.", "Press Run."),
                fc_symbols("N", "F")),
      uiOutput(ns("answer")), uiOutput(ns("kpis")),
      tabsetPanel(
        tabPanel("Comparison of N", br(), plotOutput(ns("plot_results"), height = "380px"),
                 h4(textOutput(ns("table_title"))), tableOutput(ns("table"))),
        tabPanel("Demand & forecast", br(), plotOutput(ns("plot_forecast")),
                 h4("Forecasts by period (with the best N)"), tableOutput(ns("forecast_table"))))))
  )
}

fc_best_n_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    
    demand <- fc_data_server(input, output, session, fc_sample_demand)
    
    result <- eventReactive(input$run, {
      d <- demand()
      if (input$method == "simulation") validate(need(!is.na(input$seed) && abs(input$seed) < 2e9, "Please enter a whole number of at most 9 digits as the random seed."))
      withProgress(message = "Comparing the values of N...", value = 0.5, {
        fc_best_n_analysis(d, input$method, input$nsim, input$criterion, input$seed)
      })
    })
    run_server(input, output, result)
    
    output$answer <- renderUI({
      r <- result()
      answer(sprintf("Use the average of the last %d %s. The next period is then forecast at about %s units.", r$best_n,
                     if (r$best_n == 1) "period" else "periods", round(r$next_forecast, 1)),
             if (is.null(r$share)) sprintf("This N had the smallest %s on your data.", r$criterion)
             else sprintf("It had the smallest average %s in %d simulated histories and was the best one in %s%% of them.", r$criterion, r$nsim, round(r$share[r$best_n], 1)))
    })
    output$kpis <- renderUI({
      r <- result(); b <- r$table[r$table$N == r$best_n, ]
      kpis(c("Best N" = r$best_n, "Average miss (MAD)" = round(b$MAD, 2), "Average miss in % (MAPE)" = paste0(round(b$MAPE, 2), "%"),
             "Squared miss (MSE)" = round(b$MSE, 1)))
    })
    
    output$plot_results <- renderPlot({
      r <- result(); tab <- r$table
      cols <- ifelse(tab$N == r$best_n, "#0f766e", "#b7dcd6")
      if (!is.null(r$share)) par(mfrow = c(1, 2))
      barplot(tab[[r$criterion]], names.arg = tab$N, col = cols, border = NA, xlab = "N",
              ylab = paste(r$criterion, if (!is.null(r$share)) "(average)" else ""),
              main = paste0(r$criterion, " by N \u2014 best N = ", r$best_n))
      if (!is.null(r$share)) {
        barplot(r$share, names.arg = tab$N, col = cols, border = NA, xlab = "N",
                ylab = "% of simulated series",
                main = paste0("How often each N was best (", r$criterion, ")"))
      }
    })
    
    output$table_title <- renderText({
      r <- result()
      if (is.null(r$share)) "N = 1, ..., 10" else "N = 1, ..., 10 (average over the simulated series)"
    })
    
    output$table <- renderTable({
      r <- result(); tab <- r$table
      out <- data.frame(N = tab$N, MAD = round(tab$MAD, 2), MSE = round(tab$MSE, 2), MAPE = round(tab$MAPE, 2))
      if (!is.null(r$share)) out[["Best in (% of series)"]] <- round(r$share, 1)
      out$Best <- ifelse(tab$N == r$best_n, "<-- best N", "")
      out
    }, digits = 2)
    
    output$plot_forecast <- renderPlot({
      r <- result(); d <- r$d; n <- r$best_n; f <- fc_ma_forecast(d, n); T <- length(d)
      plot(1:T, d, type = "b", pch = 16, col = "grey30", xlim = c(1, T + 1),
           ylim = range(c(d, f), na.rm = TRUE), xlab = "Period", ylab = "Demand",
           main = paste0("Actual demand and MA(", n, ") forecast"))
      lines(1:(T + 1), f, type = "b", pch = 17, lty = 2, col = "#0f766e")
      points(T + 1, f[T + 1], pch = 17, cex = 2, col = "#f59e0b")
      legend("topleft", bty = "n", pch = c(16, 17, 17), lty = c(1, 2, NA),
             col = c("grey30", "#0f766e", "#f59e0b"),
             legend = c("Actual demand", "Forecast", "Next-period forecast"))
    })
    
    output$forecast_table <- renderTable({
      r <- result(); d <- r$d; f <- fc_ma_forecast(d, r$best_n); T <- length(d)
      data.frame(Period = 1:(T + 1), `Demand (D)` = c(round(d, 2), NA),
                 `Forecast (F)` = round(f, 2), `Error (e = F - D)` = round(f - c(d, NA), 2),
                 check.names = FALSE)
    }, na = "")
  })
}

# ============================================================
# WEIGHTED MOVING AVERAGE
# ============================================================

# w: weights, most recent period first (w[1] multiplies D_(t-1)), sum(w) = 1
fc_wma_forecast <- function(d, w) {
  n <- length(w); T <- length(d)
  f <- rep(NA_real_, T)
  for (t in (n + 1):T) f[t] <- sum(w * d[(t - 1):(t - n)])
  list(fitted = f, future = sum(w * d[T:(T - n + 1)]))
}

# All sets of n non-negative weights (multiples of `step`) that sum to 1; one set per row
fc_wma_grid <- function(n, step) {
  k <- round(1 / step)
  rec <- function(n, k) {
    if (n == 1) return(matrix(k, nrow = 1))
    do.call(cbind, lapply(0:k, function(i) rbind(i, rec(n - 1, k - i))))
  }
  t(rec(n, k)) / k
}

# Searches the weights with the smallest error
fc_wma_best <- function(d, n, criterion = "MSE") {
  grid <- fc_wma_grid(n, if (n <= 4) 0.05 else 0.1)
  v <- apply(grid, 1, function(w) fc_errors(d, fc_wma_forecast(d, w)$fitted)$values[[criterion]])
  list(weights = grid[which.min(v), ], value = min(v))
}

fc_wma_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      fc_mode_ui(ns, "How should the weights be chosen?", "I will enter the weights", "Find the best weights",
                 "A weight says how important a past period is. Usually the latest period gets the largest weight."),
      fc_when(ns, "manual",
              textInput(ns("weights"), lab("Weights, latest period first (w)", "Separate them with commas. 0.5, 0.3, 0.2 means: 50% last period, 30% the one before, 20% the one before that. They are rescaled if they do not add up to 1."), value = "0.5, 0.3, 0.2")),
      fc_when(ns, "auto",
              numericInput(ns("nw"), lab("Number of past periods to weight", "Between 2 and 6."), value = 3, min = 2, max = 6, step = 1),
              fc_criterion_ui(ns)),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("How much demand should we expect, if the latest periods matter more than the older ones?",
                "Like a moving average, but every past period has its own weight. Use it when demand is stable and recent periods tell you more.",
                list("Use the sample data or upload your demand history.", "Enter the weights, or let the app find the best ones.", "Press Run."),
                fc_symbols("w", "F", "D")),
      fc_result_ui(ns)))
  )
}

fc_wma_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- fc_data_server(input, output, session, fc_sample_demand)
    r <- eventReactive(input$run, {
      d <- demand()
      if (input$mode == "auto") {
        req(input$nw)
        n <- as.integer(input$nw)
        validate(need(n >= 2 && n <= 6 && n < length(d), "Use between 2 and 6 weights (fewer than the number of periods)."))
        w <- fc_wma_best(d, n, input$criterion)$weights
      } else {
        x <- suppressWarnings(as.numeric(strsplit(gsub(";", ",", input$weights), ",")[[1]]))
        validate(need(length(x) >= 1 && !anyNA(x) && all(x >= 0) && sum(x) > 0,
                      "Enter non-negative weights separated by commas, for example 0.5, 0.3, 0.2."))
        validate(need(length(x) < length(d), "The number of weights must be smaller than the number of periods."))
        w <- x / sum(x)
      }
      res <- fc_wma_forecast(d, w)
      list(d = d, fitted = res$fitted, future = res$future, method = paste("weighted average of the last", length(w), "periods"),
           cards = c("Weights, latest first (w)" = paste(round(w, 2), collapse = " / ")))
    })
    run_server(input, output, r)
    fc_result_server(output, r)
  })
}

# ============================================================
# SIMPLE EXPONENTIAL SMOOTHING
# ============================================================

# S_t = alpha * D_t + (1 - alpha) * S_(t-1) ; the forecast for period t is S_(t-1).
# init: list(level, start) from fc_init_values()
fc_es_forecast <- function(d, a, init) {
  T <- length(d); f <- rep(NA_real_, T)
  S <- init$level
  for (t in (init$start + 1):T) {
    f[t] <- S
    S <- a * d[t] + (1 - a) * S
  }
  list(fitted = f, future = S)
}

# Tries alpha = 0.01 ... 0.99 and returns the one with the smallest error
fc_es_best <- function(d, init, criterion = "MSE", step = 0.01) {
  grid <- seq(step, 1 - step, by = step)
  v <- sapply(grid, function(a) fc_errors(d, fc_es_forecast(d, a, init)$fitted)$values[[criterion]])
  list(alpha = grid[which.min(v)], value = min(v))
}

fc_exp_smoothing_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      fc_mode_ui(ns, "How should alpha be chosen?", "I will choose alpha", "Find the best alpha",
                 "Alpha decides how strongly the forecast reacts to the latest demand."),
      fc_when(ns, "manual", fc_alpha_ui(ns)),
      fc_when(ns, "auto", fc_criterion_ui(ns)),
      fc_init_ui(ns, slope = FALSE),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("What is the current level of demand, and what should we expect next?",
                "New forecast = \u03b1 x latest demand + (1 \u2013 \u03b1) x previous forecast. Use it when demand moves around a stable level, without growth or season.",
                list("Use the sample data or upload your demand history.", "Choose alpha, or let the app find the best one.", "Press Run."),
                fc_symbols("alpha", "S0", "F", "D")),
      fc_result_ui(ns, init = TRUE)))
  )
}

fc_exp_smoothing_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- fc_data_server(input, output, session, fc_sample_demand)
    r <- eventReactive(input$run, {
      d <- demand(); s <- fc_init_spec(input)
      init <- fc_init_values(d, s$method, s$n0, s$level, 0, "es")
      a <- if (input$mode == "auto") fc_es_best(d, init, input$criterion)$alpha else input$alpha
      res <- fc_es_forecast(d, a, init)
      list(d = d, fitted = res$fitted, future = res$future, init = init, start_y = d, line = init$line,
           method = paste0("exponential smoothing with \u03b1 = ", a),
           cards = c(Alpha = as.character(a), "Starting level" = as.character(round(init$level, 2))))
    })
    run_server(input, output, r)
    fc_result_server(output, r)
    fc_init_out_server(output, r, slope = FALSE)
  })
}

# ============================================================
# SEASONAL FACTORS (quick and dirty method)
# ============================================================

# For every complete cycle: divide each demand by the average demand of its cycle.
# The seasonal factor of a season is the average of these ratios over all cycles.
fc_qd_factors <- function(d, L) {
  ncyc <- floor(length(d) / L)
  m <- matrix(d[1:(ncyc * L)], nrow = L)               # one column per cycle
  means <- colMeans(m)
  # A zero-total cycle has no defined seasonal ratios. Keep it in the
  # demand series, but omit it from the factor averages.
  means[means == 0] <- NA_real_
  ratios <- sweep(m, 2, means, "/")
  fac <- rowMeans(ratios, na.rm = TRUE)
  list(factors = fac / mean(fac), ratios = ratios, ncycles = ncyc)
}

# 1) seasonal factors (quick and dirty method)   2) deseasonalize: D / factor
# 3) forecast the deseasonalized series with simple exponential smoothing
# 4) reseasonalize: forecast * factor of the period being forecast
# spec: list(method, n0, level) = how the initial level of the smoothing is obtained
fc_sf_forecast <- function(d, L, a, h, spec) {
  T <- length(d)
  fac <- fc_qd_factors(d, L)$factors
  pos <- function(t) ((t - 1) %% L) + 1
  cT <- fac[pos(seq_len(T))]
  ds <- d / cT
  init <- fc_init_values(ds, spec$method, spec$n0, spec$level, 0, "es")
  es <- fc_es_forecast(ds, a, init)
  list(fitted = es$fitted * cT,
       future = es$future * fac[pos(T + seq_len(h))],
       factors = fac, level = es$future, ds = ds, init = init)
}

fc_sf_best <- function(d, L, spec, criterion = "MSE", step = 0.01) {
  grid <- seq(step, 1 - step, by = step)
  v <- sapply(grid, function(a) fc_errors(d, fc_sf_forecast(d, L, a, 1, spec)$fitted)$values[[criterion]])
  list(alpha = grid[which.min(v)], value = min(v))
}

fc_seasonal_factors_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      fc_season_ui(ns),
      fc_mode_ui(ns, "How should alpha be chosen?", "I will choose alpha", "Find the best alpha",
                 "After the season is removed, the demand is smoothed with alpha."),
      fc_when(ns, "manual", fc_alpha_ui(ns)),
      fc_when(ns, "auto", fc_criterion_ui(ns)),
      fc_init_ui(ns, slope = FALSE),
      fc_horizon_ui(ns),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("Which months are strong or weak, and what should we expect in each of them?",
                "Quick and dirty method: every period is divided by the average of its year. Use it when demand has a season but no growth.",
                list("Use the sample data or upload at least two full seasons.", "Enter the season length and choose alpha, or let the app find it.", "Press Run."),
                fc_symbols("c", "L", "alpha", "S0")),
      tabsetPanel(
        tabPanel("Forecast", br(), fc_result_ui(ns, init = TRUE)),
        tabPanel("Seasonal factors", br(),
                 h4(textOutput(ns("qd_title"))),
                 plotOutput(ns("plot_factors"), height = "300px"),
                 h4("Seasonal factors and the ratios of every cycle"),
                 tableOutput(ns("ratio_table")),
                 h4("Actual demand and demand without the season"),
                 plotOutput(ns("plot_deseason"), height = "300px"),
                 p(strong("How it works:"), "each period's demand is divided by the average of its own cycle (for example its year).",
                   "The factor of a season is the average of these ratios. The demand without the season is then smoothed",
                   "and multiplied by the factor of the period to be forecast."))
      )))
  )
}

fc_seasonal_factors_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- fc_data_server(input, output, session, fc_sample_seasonal_flat, min_obs = 6)
    r <- eventReactive(input$run, {
      d <- demand(); L <- fc_season_ok(input$L, d)
      fc_check_season(d, L)
      qd <- fc_qd_factors(d, L)
      validate(need(all(is.finite(qd$factors) & qd$factors > 0),
                    "Each season needs positive demand in at least one complete cycle."))
      spec <- fc_init_spec(input); req(input$h)
      a <- if (input$mode == "auto") fc_sf_best(d, L, spec, input$criterion)$alpha else input$alpha
      res <- fc_sf_forecast(d, L, a, fc_h(input$h), spec)
      list(d = d, fitted = res$fitted, future = res$future, init = res$init, start_y = res$ds, L = L, q = qd,
           method = paste0("seasonal factors and exponential smoothing with \u03b1 = ", a),
           cards = c(Alpha = as.character(a), "Current level without season" = as.character(round(res$level, 1))))
    })
    run_server(input, output, r)
    fc_result_server(output, r)
    fc_init_out_server(output, r, slope = FALSE, what = "demand without season")
    
    output$qd_title <- renderText(paste0("Seasonal factors from ", r()$q$ncycles, " full cycles of ", r()$L, " periods", if (anyNA(r()$q$ratios)) " (zero-total cycles excluded from factors)" else ""))
    output$plot_factors <- renderPlot({
      f <- r()$q$factors
      barplot(f, names.arg = seq_along(f), col = ifelse(f >= 1, "#0f766e", "#b7dcd6"), border = NA,
              xlab = "Season", ylab = "Seasonal factor", main = "Seasonal factors (dark: stronger than an average period)")
      abline(h = 1, lty = 2, col = "grey40")
    })
    output$ratio_table <- renderTable({
      q <- r()$q
      out <- data.frame(Season = seq_len(r()$L), `Seasonal factor` = round(q$factors, 3), check.names = FALSE)
      for (j in seq_len(ncol(q$ratios))) out[[paste("Cycle", j, "ratio")]] <- round(q$ratios[, j], 3)
      out
    }, digits = 3)
    output$plot_deseason <- renderPlot({
      dd <- r()$d; T <- length(dd); ds <- r()$start_y
      plot(seq_len(T), dd, type = "b", pch = 16, col = "grey30", ylim = range(c(dd, ds)),
           xlab = "Period", ylab = "Demand", main = "Actual demand and demand without the season")
      lines(seq_len(T), ds, type = "b", pch = 17, col = "#0f766e")
      legend("topleft", bty = "n", pch = c(16, 17), lty = 1, col = c("grey30", "#0f766e"),
             legend = c("Actual demand", "Demand without the season"))
    })
  })
}

# ============================================================
# STATIONARY SERIES: menu
# ============================================================
fc_stationary_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Moving Average", fc_moving_average_ui(ns("ma"))),
    tabPanel("Best N (MA)", fc_best_n_ui(ns("best_n"))),
    tabPanel("Weighted Moving Average", fc_wma_ui(ns("wma"))),
    tabPanel("Simple Exponential Smoothing", fc_exp_smoothing_ui(ns("es"))),
    tabPanel("Seasonal Factors (Quick and Dirty)", fc_seasonal_factors_ui(ns("sf")))
  )
}

fc_stationary_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_moving_average_server("ma")
    fc_best_n_server("best_n")
    fc_wma_server("wma")
    fc_exp_smoothing_server("es")
    fc_seasonal_factors_server("sf")
  })
}


# ############################################################
# 3. TREND SERIES
# ############################################################

# ============================================================
# HOLT'S METHOD (double exponential smoothing)
# ============================================================

# L_t = alpha * D_t + (1 - alpha) * (L_(t-1) + T_(t-1))
# T_t = beta * (L_t - L_(t-1)) + (1 - beta) * T_(t-1)
# The forecast for period t is L_(t-1) + T_(t-1).
# init: list(level, slope, start) from fc_init_values()
fc_holt_forecast <- function(d, a, b, init, h = 1) {
  T <- length(d)
  L <- init$level; Tr <- init$slope
  f <- rep(NA_real_, T); Ls <- rep(NA_real_, T); Ts <- rep(NA_real_, T)
  if (init$start > 0) { Ls[init$start] <- L; Ts[init$start] <- Tr }
  for (t in (init$start + 1):T) {
    f[t] <- L + Tr
    Ln <- a * d[t] + (1 - a) * (L + Tr)
    Tn <- b * (Ln - L) + (1 - b) * Tr
    L <- Ln; Tr <- Tn
    Ls[t] <- L; Ts[t] <- Tr
  }
  list(f = f, L = Ls, Tr = Ts, future = L + (1:h) * Tr)     # F_(T+k) = L_T + k * T_T
}

# Tries alpha and beta from 0.01 to 0.99 and returns the best pair
fc_holt_best <- function(d, init, criterion = "MSE", step = 0.01) {
  grid <- seq(step, 1 - step, by = step)
  best <- Inf; a_best <- NA; b_best <- NA
  for (a in grid) for (b in grid) {
    v <- fc_errors(d, fc_holt_forecast(d, a, b, init)$f)$values[[criterion]]
    if (is.finite(v) && v < best) { best <- v; a_best <- a; b_best <- b }
  }
  list(alpha = a_best, beta = b_best, value = best)
}

fc_holt_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      fc_mode_ui(ns, "How should alpha and beta be chosen?", "I will choose them", "Find the best alpha and beta",
                 "Alpha controls how fast the level reacts, beta how fast the growth per period reacts."),
      fc_when(ns, "manual", fc_alpha_ui(ns),
              sliderInput(ns("beta"), lab("Beta (\u03b2): how fast the trend reacts", "Near 1: the growth per period is updated quickly. Near 0: it stays almost constant."),
                          min = 0.01, max = 0.99, value = 0.2, step = 0.01)),
      fc_when(ns, "auto", fc_criterion_ui(ns)),
      fc_init_ui(ns, slope = TRUE),
      fc_horizon_ui(ns, "horizon", 3, 24),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("Demand is growing or falling: where will it be in the next periods?",
                "Holt's method follows two things: the current level and the growth per period. Forecast = level + periods ahead x slope.",
                list("Use the sample data or upload your demand history.", "Choose alpha and beta, or let the app find them.", "Press Run."),
                fc_symbols("alpha", "beta", "S0", "G0", "F")),
      fc_result_ui(ns, init = TRUE, extra = tagList(h4("Level and slope in every period"), tableOutput(ns("detail_table"))))))
  )
}

fc_holt_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- fc_data_server(input, output, session, fc_sample_trend)
    r <- eventReactive(input$run, {
      d <- demand(); s <- fc_init_spec(input); req(input$horizon)
      init <- fc_init_values(d, s$method, s$n0, s$level, s$slope, "holt")
      p <- if (input$mode == "auto") withProgress(message = "Searching the best alpha and beta...", value = 0.5,
                                                  fc_holt_best(d, init, input$criterion))
           else list(alpha = input$alpha, beta = input$beta)
      res <- fc_holt_forecast(d, p$alpha, p$beta, init, fc_h(input$horizon))
      list(d = d, fitted = res$f, future = res$future, init = init, start_y = d, line = init$line, res = res,
           method = paste0("Holt with \u03b1 = ", p$alpha, " and \u03b2 = ", p$beta),
           cards = c("Growth per period" = as.character(round(tail(res$Tr, 1), 2)), Alpha = as.character(p$alpha), Beta = as.character(p$beta)))
    })
    run_server(input, output, r)
    fc_result_server(output, r)
    fc_init_out_server(output, r)
    output$detail_table <- renderTable({
      s <- r()$res; d <- r()$d
      data.frame(Period = seq_along(d), `Demand (D)` = round(d, 2), Level = round(s$L, 2), Slope = round(s$Tr, 2), check.names = FALSE)
    }, na = "")
  })
}

# ============================================================
# TREND SERIES: menu
# ============================================================
fc_trend_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Holt's Method", fc_holt_ui(ns("holt")))
  )
}

fc_trend_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_holt_server("holt")
  })
}


# ############################################################
# 4. SEASONAL SERIES
# ############################################################

# ============================================================
# SEASONAL DECOMPOSITION (centered moving average)
# ============================================================

# Seasonal factors with the centered moving average: demand / centered average (or the difference
# for an additive pattern), averaged over the same seasons and normed to add up to L (or 0).
# fill = TRUE: the periods without a centered average get the mean of the nearest L/2 averages.
fc_cma_factors <- function(d, L, type = "multiplicative", fill = FALSE) {
  w <- if (L %% 2 == 0) c(0.5, rep(1, L - 1), 0.5) / L else rep(1 / L, L)
  cma <- as.numeric(stats::filter(d, w))
  if (fill) {
    ok <- which(!is.na(cma)); v <- cma[ok]; k <- min(L %/% 2, length(v))
    cma[seq_len(ok[1] - 1)] <- mean(head(v, k))
    cma[seq(max(ok) + 1, length(d))] <- mean(tail(v, k))
  }
  r <- if (type == "multiplicative") d / cma else d - cma
  f <- as.numeric(tapply(r, (seq_along(d) - 1) %% L + 1, mean, na.rm = TRUE))
  list(factors = if (type == "multiplicative") f * L / sum(f) else f - mean(f), cma = cma)
}

# 1) centered moving average -> trend   2) ratio (or difference) to trend -> seasonal factors
# 3) straight line fitted to the trend   4) forecast = trend line x seasonal factor
#
# method = "classical": seasonal factors from the complete centered averages only; the line is
#                       fitted to the centered moving averages (steps 1-4 above)
# method = "textbook" : the steps of Nahmias, Section 2.9 (Example 2.7). The first and the last periods
#                       have no centered average; they get the mean of the nearest ones. The line is
#                       fitted to the deseasonalized demand.
fc_decomp_forecast <- function(d, L, type = "multiplicative", h = 1, method = "classical") {
  T <- length(d); t_idx <- seq_len(T)
  dec <- decompose(ts(d, frequency = L), type = type)
  if (method == "textbook") {
    f <- fc_cma_factors(d, L, type, fill = TRUE)
    base <- if (type == "multiplicative") d / f$factors[((t_idx - 1) %% L) + 1] else d - f$factors[((t_idx - 1) %% L) + 1]
    # the same picture as decompose(), but with the values of this method
    dec$trend[] <- f$cma; dec$figure <- f$factors; dec$seasonal[] <- f$factors[((t_idx - 1) %% L) + 1]
    dec$random[] <- if (type == "multiplicative") d / (dec$trend * dec$seasonal) else d - dec$trend - dec$seasonal
  } else base <- as.numeric(dec$trend)
  tr  <- base; ok <- !is.na(tr)
  fit <- lm(y ~ t, data = data.frame(y = tr[ok], t = t_idx[ok]))
  a <- unname(coef(fit)[1]); b <- unname(coef(fit)[2])
  s <- as.numeric(dec$figure)
  pos <- function(t) ((t - 1) %% L) + 1
  comb <- function(t) if (type == "multiplicative") (a + b * t) * s[pos(t)] else (a + b * t) + s[pos(t)]
  list(fitted = comb(t_idx), future = comb(T + seq_len(h)), dec = dec,
       intercept = a, slope = b, seasonal = s)
}

fc_decomp_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      fc_season_ui(ns),
      radioButtons(ns("type"), lab("How does the season change demand?", "Percentages: the seasonal swing grows when demand grows (most common). Fixed amounts: the swing always has the same size in units."),
                   choices = c("By a percentage (multiplicative)" = "multiplicative",
                               "By a fixed amount (additive)" = "additive")),
      radioButtons(ns("method"), lab("Calculation", "Textbook steps: the first and last periods also get a moving average, and the trend line is fitted to the demand without the season. Use it to check calculations done by hand."),
                   choices = c("Classical (complete moving averages only)" = "classical",
                               "Textbook steps (Nahmias, Section 2.9)" = "textbook")),
      fc_horizon_ui(ns),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("How much of our demand is growth and how much is season?",
                "Splits demand into a trend line and seasonal factors, then puts them together again to forecast. Use it when demand grows and has a season.",
                list("Use the sample data or upload at least two full seasons.", "Enter the season length.", "Press Run."),
                fc_symbols("c", "L", "F")),
      tabsetPanel(
        tabPanel("Forecast", br(), fc_result_ui(ns)),
        tabPanel("Decomposition", br(),
                 plotOutput(ns("components"), height = "480px"),
                 h4("Trend line and seasonal factors"),
                 textOutput(ns("trend_text")),
                 tableOutput(ns("seasonal_table")))
      )))
  )
}

fc_decomp_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- fc_data_server(input, output, session, fc_sample_seasonal, min_obs = 6)
    r <- eventReactive(input$run, {
      d <- demand(); L <- fc_season_ok(input$L, d); req(input$h)
      fc_check_season(d, L, input$type)
      res <- fc_decomp_forecast(d, L, input$type, fc_h(input$h), input$method)
      list(d = d, fitted = res$fitted, future = res$future, res = res, L = L,
           method = "trend line combined with seasonal factors",
           cards = c("Growth per period" = as.character(round(res$slope, 2))))
    })
    run_server(input, output, r)
    fc_result_server(output, r)
    output$components <- renderPlot(plot(r()$res$dec))
    output$trend_text <- renderText(paste0("Trend line: demand without season = ", round(r()$res$intercept, 2),
                                           " + ", round(r()$res$slope, 3), " x period"))
    output$seasonal_table <- renderTable({
      data.frame(Season = seq_len(r()$L), `Seasonal factor` = round(r()$res$seasonal, 3), check.names = FALSE)
    }, digits = 3)
  })
}

# ============================================================
# WINTERS' METHOD (multiplicative seasonality + trend)
# ============================================================

# Initial values:
#  - seasonal factors: centered moving averages (as suggested in Nahmias, Section 2.9). The quick and
#    dirty factors are for series without a trend; with a trend they contain a part of the trend,
#    which would then be counted twice (in the factors and in the slope).
#  - level and slope (of the deseasonalized series), chosen by the user:
#      "regression": a straight line fitted to the first two seasons (intercept and slope)
#      "manual"    : typed by the user
#      "simple"    : first demand and the difference of the first two demands
fc_winters_prep <- function(d, L, init = "regression", level = 0, slope = 0) {
  T <- length(d)
  pos <- function(t) ((t - 1) %% L) + 1
  fac <- fc_cma_factors(d, L)$factors
  ds  <- d / fac[pos(seq_len(T))]
  line <- NULL
  if (init == "manual") {
    S0 <- level; G0 <- slope
  } else if (init == "regression") {
    line <- fc_regression_line(ds, min(T, 2 * L))
    S0 <- line$a; G0 <- line$b
  } else {
    S0 <- ds[1]; G0 <- ds[2] - ds[1]
  }
  list(factors = fac, S0 = S0, G0 = G0, L = L, skip_first = (init == "simple"), ds = ds,
       init = list(level = S0, slope = G0, start = 0L, method = init, line = line))
}

fc_winters_core <- function(d, p, a, b, g, h = 1) {
  T <- length(d); L <- p$L
  pos <- function(t) ((t - 1) %% L) + 1
  S <- p$S0; G <- p$G0; cf <- p$factors
  f <- rep(NA_real_, T)
  for (t in seq_len(T)) {
    k <- pos(t); ck <- cf[k]
    f[t]  <- (S + G) * ck                              # F_t
    Sn    <- a * d[t] / ck + (1 - a) * (S + G)         # level
    G     <- b * (Sn - S) + (1 - b) * G                # trend
    cf[k] <- g * d[t] / Sn + (1 - g) * ck              # seasonal factor
    cf    <- cf * L / sum(cf)                          # norm the factors so that they add up to L
    S     <- Sn
  }
  if (isTRUE(p$skip_first)) f[1] <- NA_real_           # the first forecast is not meaningful here
  list(fitted = f, future = (S + (1:h) * G) * cf[pos(T + 1:h)],
       level = S, slope = G, final_factors = cf)
}

# Tries alpha, beta, gamma = 0.05, 0.10, ..., 0.95
fc_winters_best <- function(d, p, criterion = "MSE", step = 0.05) {
  grid <- seq(step, 1 - step, by = step)
  best <- Inf; par <- c(NA, NA, NA)
  for (a in grid) for (b in grid) for (g in grid) {
    v <- fc_errors(d, fc_winters_core(d, p, a, b, g)$fitted)$values[[criterion]]
    if (is.finite(v) && v < best) { best <- v; par <- c(a, b, g) }
  }
  list(alpha = par[1], beta = par[2], gamma = par[3], value = best)
}

fc_winters_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      step_h(2, "Method"),
      fc_season_ui(ns),
      fc_mode_ui(ns, "How should alpha, beta and gamma be chosen?", "I will choose them", "Find the best combination",
                 "Alpha: level, beta: trend, gamma: season. The search can take a few seconds."),
      fc_when(ns, "manual", fc_alpha_ui(ns),
              sliderInput(ns("beta"), lab("Beta (\u03b2): how fast the trend reacts", "Near 1: the growth per period is updated quickly. Near 0: it stays almost constant."), min = 0.01, max = 0.99, value = 0.1, step = 0.01),
              sliderInput(ns("gamma"), lab("Gamma (\u03b3): how fast the season reacts", "Near 1: the seasonal factors follow the last season. Near 0: they stay almost constant."), min = 0.01, max = 0.99, value = 0.3, step = 0.01)),
      fc_when(ns, "auto", fc_criterion_ui(ns)),
      fc_init_ui(ns, slope = TRUE, n_label = FALSE),
      fc_horizon_ui(ns),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("Demand grows and has a season: what should we expect in every month of the next year?",
                "Winters' method follows the level, the growth per period and the seasonal factors, and updates all three with every new period.",
                list("Use the sample data or upload at least two full seasons.", "Enter the season length and choose the constants, or let the app find them.", "Press Run."),
                fc_symbols("alpha", "beta", "gamma", "S0", "G0", "c", "L")),
      tabsetPanel(
        tabPanel("Forecast", br(), fc_result_ui(ns, init = TRUE)),
        tabPanel("Seasonal factors", br(), h4("Seasonal factors at the start and after the last period"), tableOutput(ns("factor_table")),
                 p("The factors at the start are the ratios of demand to its centered moving average. The starting level and slope belong to the demand without the season."))
      )))
  )
}

fc_winters_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    demand <- fc_data_server(input, output, session, fc_sample_seasonal, min_obs = 6)
    r <- eventReactive(input$run, {
      d <- demand(); L <- fc_season_ok(input$L, d); req(input$h)
      fc_check_season(d, L)
      s <- fc_init_spec(input)
      prep <- fc_winters_prep(d, L, s$method, s$level, s$slope)
      p <- if (input$mode == "auto") withProgress(message = "Searching the best alpha, beta and gamma...", value = 0.5,
                                                  fc_winters_best(d, prep, input$criterion))
           else list(alpha = input$alpha, beta = input$beta, gamma = input$gamma)
      res <- fc_winters_core(d, prep, p$alpha, p$beta, p$gamma, fc_h(input$h))
      list(d = d, fitted = res$fitted, future = res$future, init = prep$init, start_y = prep$ds, prep = prep, res = res,
           method = paste0("Winters with \u03b1 = ", p$alpha, ", \u03b2 = ", p$beta, ", \u03b3 = ", p$gamma),
           cards = c("Growth per period" = as.character(round(res$slope, 2)),
                     "Alpha / beta / gamma" = paste(p$alpha, p$beta, p$gamma, sep = " / ")))
    })
    run_server(input, output, r)
    fc_result_server(output, r)
    fc_init_out_server(output, r, what = "demand without season")
    output$factor_table <- renderTable({
      data.frame(Season = seq_len(r()$prep$L), `Factor at the start` = round(r()$prep$factors, 3),
                 `Factor after the last period` = round(r()$res$final_factors, 3), check.names = FALSE)
    }, digits = 3)
  })
}

# ============================================================
# SEASONAL SERIES: menu
# ============================================================
fc_seasonal_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("Seasonal Decomposition (MA)", fc_decomp_ui(ns("decomp"))),
    tabPanel("Winters' Method", fc_winters_ui(ns("winters")))
  )
}

fc_seasonal_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_decomp_server("decomp")
    fc_winters_server("winters")
  })
}

# ############################################################
# 5. BOX-JENKINS (AR, MA, ARMA, ARIMA)
# ############################################################

# Label of a fitted model, for example "AR(2)", "ARMA(1,1)" or "ARIMA(1,1,0)(0,1,0)[12]"
fc_bj_label <- function(fit, kind) {
  a <- fit$arma
  p <- a[1]; q <- a[2]; P <- a[3]; Q <- a[4]; m <- a[5]; d <- a[6]; D <- a[7]
  switch(kind,
         AR   = paste0("AR(", p, ")"),
         MA   = paste0("MA(", q, ")"),
         ARMA = paste0("ARMA(", p, ",", q, ")"),
         {
           s <- paste0("ARIMA(", p, ",", d, ",", q, ")")
           if (m > 1 && (P + D + Q) > 0) s <- paste0(s, "(", P, ",", D, ",", Q, ")[", m, "]")
           s
         })
}

# Estimates the model. mode = "manual" uses the orders given by the user,
# mode = "auto" searches for the best model by `criterion` ("aicc", "aic" or "bic").
fc_bj_estimate <- function(y, kind, mode, p = 1, d = 0, q = 1, P = 0, D = 0, Q = 0,
                           period = 1, constant = TRUE, criterion = "aicc", auto_d = "auto") {
  fit_one <- function(p, d, q, P = 0, D = 0, Q = 0, drift = TRUE, method = "CSS-ML") {
    forecast::Arima(y, order = c(p, d, q),
                    seasonal = list(order = c(P, D, Q), period = max(period, 1)),
                    include.mean  = constant && (d + D) == 0,
                    include.drift = drift && constant && (d + D) == 1, method = method)
  }
  if (mode == "manual") {
    est <- function(method) switch(kind,
                                   AR   = fit_one(p, 0, 0, method = method),
                                   MA   = fit_one(0, 0, q, method = method),
                                   ARMA = fit_one(p, 0, q, method = method),
                                   fit_one(p, d, q, P, D, Q, method = method))
    # Some models have no valid quick starting values; these are estimated by full maximum likelihood
    return(tryCatch(est("CSS-ML"), error = function(e) est("ML")))
  }
  # The ARIMA search contains every candidate of the AR, MA and ARMA tabs, estimated in the same
  # way. So for the same series and d = 0 it finds the same model or one with a smaller criterion.
  ar   <- data.frame(p = 1:6, q = 0)
  ma   <- data.frame(p = 0, q = 1:6)
  arma <- expand.grid(p = 1:4, q = 1:4)
  grid <- switch(kind, AR = ar, MA = ma, ARMA = arma, rbind(data.frame(p = 0, q = 0), ar, ma, arma))
  grid$drift <- TRUE

  # Differencing (ARIMA only): chosen by the user or by the augmented Dickey-Fuller unit-root test
  dd <- 0; DD <- 0
  if (kind == "ARIMA") {
    if (period > 1) DD <- tryCatch(forecast::nsdiffs(y), error = function(e) 0)
    z <- if (DD > 0) diff(y, lag = period, differences = DD) else y
    dd <- if (auto_d == "auto") tryCatch(forecast::ndiffs(z, test = "adf"), error = function(e) 0) else as.integer(auto_d)
    if (constant && dd + DD == 1) grid <- rbind(grid, transform(grid, drift = FALSE))   # with and without drift
  }

  # A model whose MA part is not invertible (a root on the unit circle) is not a usable model
  invertible <- function(fit) {
    th <- fit$model$theta
    k <- which(abs(th) > 1e-8)
    length(k) == 0 || min(Mod(polyroot(c(1, th[seq_len(max(k))])))) > 1.01
  }
  fits <- lapply(seq_len(nrow(grid)), function(i) {
    f <- tryCatch(fit_one(grid$p[i], dd, grid$q[i], D = DD, drift = grid$drift[i]), error = function(e) NULL)
    if (is.null(f) || !is.finite(f[[criterion]])) NULL else f
  })
  fits <- Filter(Negate(is.null), fits)
  usable <- vapply(fits, invertible, logical(1))
  if (any(usable)) fits <- fits[usable]
  if (kind == "ARIMA" && period > 1) {                       # models with seasonal AR / MA terms
    fits <- c(fits, list(tryCatch(
      forecast::auto.arima(y, d = dd, D = DD, ic = criterion, approximation = FALSE,
                           allowdrift = constant, allowmean = constant), error = function(e) NULL)))
  }
  fits <- Filter(Negate(is.null), fits)
  if (length(fits) == 0) stop("none of the candidate models could be estimated")
  fits <- fits[order(vapply(fits, function(f) f[[criterion]], numeric(1)))]
  best <- fits[[1]]
  attr(best, "search") <- list(
    criterion = criterion, d = dd, D = DD, d_by_test = kind == "ARIMA" && auto_d == "auto",
    table = data.frame(Model = vapply(fits, fc_bj_name, character(1), kind = kind),
                       AICc = vapply(fits, function(f) f$aicc, numeric(1)),
                       AIC = vapply(fits, function(f) f$aic, numeric(1)),
                       BIC = vapply(fits, function(f) f$bic, numeric(1)), stringsAsFactors = FALSE))
  best
}

# Label for the search table: adds the equivalent simple model and the drift term,
# for example "ARIMA(2,0,0) = AR(2)" or "ARIMA(0,1,1) with drift"
fc_bj_name <- function(fit, kind) {
  s <- fc_bj_label(fit, kind)
  a <- fit$arma
  if (kind == "ARIMA" && sum(a[c(3, 4, 6, 7)]) == 0 && a[1] + a[2] > 0) {
    s <- paste(s, "=", fc_bj_label(fit, if (a[2] == 0) "AR" else if (a[1] == 0) "MA" else "ARMA"))
  }
  if ("drift" %in% names(fit$coef)) s <- paste(s, "with drift")
  s
}

# Explains the result of the ARIMA search next to the result of the AR tab
fc_bj_search_note <- function(fit) {
  s <- attr(fit, "search")
  if (is.null(s)) return(NULL)
  lab <- c(aicc = "AICc", aic = "AIC", bic = "BIC")[[s$criterion]]
  if (s$d + s$D > 0) {
    how <- if (s$D > 0) "a seasonal difference was taken" else if (s$d_by_test)
      "the unit-root test (ADF) says that the series is not stationary" else "you chose the differencing"
    return(paste0("The series was differenced (d = ", s$d, if (s$D > 0) paste0(", D = ", s$D), ") because ", how,
                  ". This is a different model from the AR, MA and ARMA tabs, which do not difference the series, and ",
                  lab, " values with different differencing cannot be compared. Choose d = 0 (and seasonal period 1) to compare with those tabs."))
  }
  ar <- s$table[grepl("= AR(", s$table$Model, fixed = TRUE), ]
  if (nrow(ar) == 0) return(NULL)
  if (ar$Model[1] == s$table$Model[1]) return(paste0("No differencing was needed and the best model is a pure AR model, so the AR tab gives the same result for the same series: ", ar$Model[1], "."))
  paste0("No differencing was needed. The best pure AR model (the result of the AR tab for the same series) is ", ar$Model[1], " with ", lab, " = ",
         round(ar[[lab]][1], 2), "; ", s$table$Model[1], " is chosen because its ", lab, " is smaller (",
         round(s$table[[lab]][1], 2), ").")
}

fc_bj_ui <- function(id, kind) {
  ns <- NS(id)
  p_in <- function(min) numericInput(ns("p"), lab("AR order (p)", "How many past values the model looks at. The PACF chart helps: it drops after lag p."), value = 1, min = min, max = 10, step = 1)
  q_in <- function(min) numericInput(ns("q"), lab("MA order (q)", "How many past forecast errors the model looks at. The ACF chart helps: it drops after lag q."), value = 1, min = min, max = 10, step = 1)
  manual <- switch(kind,
                   AR = p_in(1), MA = q_in(1), ARMA = tagList(p_in(1), q_in(1)),
                   ARIMA = tagList(
                     p_in(0),
                     numericInput(ns("d"), lab("Differencing (d)", "How many times the change from period to period is taken instead of the value itself. 1 removes a straight trend."), value = 1, min = 0, max = 2, step = 1),
                     q_in(0),
                     conditionalPanel(
                       condition = sprintf("input['%s'] > 1", ns("period")),
                       numericInput(ns("P"), lab("Seasonal AR order (P)", "Like p, but for the same season of earlier years."), value = 0, min = 0, max = 3, step = 1),
                       numericInput(ns("D"), lab("Seasonal differencing (D)", "1 takes the change compared with the same season of the previous year."), value = 0, min = 0, max = 1, step = 1),
                       numericInput(ns("Q"), lab("Seasonal MA order (Q)", "Like q, but for the same season of earlier years."), value = 0, min = 0, max = 3, step = 1))))
  search_note <- switch(kind,
                        AR   = "The app tries p = 1 to 6 and keeps the best model.",
                        MA   = "The app tries q = 1 to 6 and keeps the best model.",
                        ARMA = "The app tries p = 1 to 4 and q = 1 to 4 and keeps the best model.",
                        "The app tries every model of the AR, MA and ARMA tabs on the (differenced) data and keeps the best one. Seasonal terms are added if the seasonal period is larger than 1.")
  sym <- list(p = c("p", "AR order", "number of past values in the model"), q = c("q", "MA order", "number of past forecast errors in the model"),
              d = c("d", "Differencing", "how often the change between periods is taken to remove a trend"),
              acf = c("ACF", "Autocorrelation", "how strongly a period is related to earlier periods"),
              pacf = c("PACF", "Partial autocorrelation", "the direct relation at one lag, without the lags in between"),
              ic = c("AIC", "AICc, AIC and BIC", "scores that reward a good fit and punish extra parameters. Smaller is better"),
              pi = c("80%", "Prediction interval", "the range that contains the real demand with 80% (or 95%) probability"))
  use <- switch(kind, AR = c("p", "acf", "pacf", "ic", "pi"), MA = c("q", "acf", "pacf", "ic", "pi"),
                ARMA = c("p", "q", "acf", "pacf", "ic", "pi"), c("p", "d", "q", "acf", "pacf", "ic", "pi"))
  what <- switch(kind,
                 AR = "AR model: each value depends on the previous p values. Use it for demand without a trend.",
                 MA = "MA model: each value depends on the previous q forecast errors. Use it for demand without a trend.",
                 ARMA = "ARMA model: combines the previous p values and the previous q forecast errors. Use it for demand without a trend.",
                 "ARIMA model: an ARMA model on the changes from period to period. Use it when demand has a trend.")
  sidebarLayout(
    sidebarPanel(
      fc_data_ui(ns),
      if (kind == "ARIMA")
        helpText("The sample data of this tab has a trend and is different from the sample of the AR, MA and ARMA tabs. To compare the tabs, upload the same file in each of them."),
      step_h(2, "Model"),
      if (kind == "ARIMA")
        numericInput(ns("period"), lab("Seasonal period", "1 = no season, 12 = monthly data, 4 = quarterly data."), value = 1, min = 1, step = 1),
      radioButtons(ns("mode"), lab("How should the orders be chosen?", "Not sure? Let the app find the best model."),
                   choices = c("Find the best model" = "auto", "I will enter the orders" = "manual")),
      fc_when(ns, "manual", manual),
      fc_when(ns, "auto",
              selectInput(ns("criterion"), lab("Best means the smallest", "All three reward a good fit and punish extra parameters. BIC prefers the simplest models."),
                          choices = c("AICc (recommended)" = "aicc", "AIC" = "aic", "BIC" = "bic")),
              if (kind == "ARIMA")
                selectInput(ns("auto_d"), lab("Differencing (d)", "The test checks if the data has a trend that must be removed first."),
                            choices = c("Decide with a unit-root test (ADF)" = "auto", "d = 0" = "0", "d = 1" = "1", "d = 2" = "2")),
              helpText(search_note)),
      checkboxInput(ns("const"), lab("Include a constant", "The average level of the series (or, after differencing, its average growth). Usually yes."), value = TRUE),
      fc_horizon_ui(ns, max = 60),
      run_ui(ns)
    ),
    mainPanel(result_panel(
      ns, guide("What does a statistical model expect for the next periods, and how sure is it?", what,
                list("Use the sample data or upload at least 12 periods.", "Let the app find the best model, or enter the orders yourself.",
                     "Press Run. The ACF and PACF charts in the results help you to try other orders."),
                unname(sym[use])),
      uiOutput(ns("answer")), uiOutput(ns("kpis")),
      tabsetPanel(
        tabPanel("Forecast", br(), plotOutput(ns("plot_fc"), height = "380px"),
                 h4("Forecasts with 80% and 95% prediction intervals"), tableOutput(ns("fc_table"))),
        tabPanel("Time series plot", br(), plotOutput(ns("plot_ts"), height = "380px")),
        tabPanel("ACF and PACF", br(), plotOutput(ns("plot_acf"), height = "480px"),
                 p("The ACF shows how strongly each period is related to earlier periods. The PACF shows the direct relation",
                   "at each lag after removing the shorter lags. Bars outside the dashed blue lines are statistically significant."),
                 p("The PACF often suggests p (it drops after lag p for an AR process) and the ACF suggests q (it drops after lag q for an MA process).")),
        tabPanel("Parameter estimates", br(),
                 h4("Parameter estimates"), tableOutput(ns("param_table")),
                 p("Estimated by maximum likelihood. A p-value below 0.05 means that the parameter matters."),
                 h4("Model statistics"), tableOutput(ns("stat_table")),
                 h4("How accurate was the model in the past?"), tableOutput(ns("error_table")),
                 plotOutput(ns("plot_fit"), height = "320px"),
                 plotOutput(ns("plot_resid"), height = "300px")),
        tabPanel("Models compared", br(), uiOutput(ns("search_info")), tableOutput(ns("search_table")))
      )))
  )
}

fc_bj_server <- function(id, kind) {
  moduleServer(id, function(input, output, session) {
    sample_df <- if (kind == "ARIMA") fc_sample_arima else fc_sample_arma
    demand <- fc_data_server(input, output, session, sample_df, min_obs = 12)
    ival <- function(x, default) if (is.null(x) || is.na(x)) default else as.integer(x)
    
    r <- eventReactive(input$run, {
      d <- demand(); m <- ival(input$period, 1L)
      validate(need(m >= 1, "The seasonal period must be 1 or more."))
      validate(need(length(d) >= 2 * m + 4, "Not enough data for this seasonal period."),
               need(length(unique(d)) > 1, "All demand values are the same, so there is nothing to model."))
      req(input$h); h <- fc_h(input$h)
      if (input$mode != "auto") {
        ord <- c(input$p, input$q, input$d, if (m > 1) c(input$P, input$D, input$Q))
        validate(need(!anyNA(ord), "Please enter all orders of the model."),
                 need(all(is.na(ord) | (ord >= 0 & ord <= 10)), "The orders of the model must be between 0 and 10."))
      }
      y <- ts(d, frequency = m)
      fit <- withProgress(message = "Fitting the model...", value = 0.5, tryCatch(
        fc_bj_estimate(y, kind, input$mode,
                       p = ival(input$p, 1L), d = ival(input$d, 0L), q = ival(input$q, 1L),
                       P = ival(input$P, 0L), D = ival(input$D, 0L), Q = ival(input$Q, 0L),
                       period = m, constant = isTRUE(input$const), criterion = input$criterion,
                       auto_d = if (is.null(input$auto_d)) "auto" else input$auto_d),
        error = function(e) e))
      validate(need(!inherits(fit, "error"),
                    "This model could not be estimated from your data. Try smaller orders, or choose 'Find the best model'."))
      list(y = y, fit = fit, fc = forecast::forecast(fit, h = h))
    })
    run_server(input, output, r)
    errors <- reactive(fc_errors(as.numeric(r()$y), as.numeric(fitted(r()$fit))))
    
    output$answer <- renderUI({
      f <- r()$fc; e <- errors()$values
      answer(sprintf("Plan for about %s units in period %d (80%% range: %s to %s).", round(f$mean[1], 1), length(r()$y) + 1,
                     round(f$lower[1, 1], 1), round(f$upper[1, 1], 1)),
             sprintf("Model: %s. In the past it missed the demand by %s units (%s%%) on average.",
                     fc_bj_label(r()$fit, kind), round(e[["MAD"]], 1), round(e[["MAPE"]], 1)))
    })
    output$kpis <- renderUI({
      f <- r()$fit; e <- errors()$values
      note <- if (kind == "ARIMA") fc_bj_search_note(f)
      tagList(kpis(c("Model" = fc_bj_label(f, kind), "Forecast, next period" = round(r()$fc$mean[1], 2),
                     "Average miss (MAD)" = round(e[["MAD"]], 2), "AICc" = round(f$aicc, 1), "AIC" = round(f$aic, 1), "BIC" = round(f$bic, 1))),
              if (!is.null(note)) p(note))
    })
    output$search_info <- renderUI({
      s <- attr(r()$fit, "search")
      if (is.null(s)) return(p(em("Choose 'Find the best model' to see the models that were compared.")))
      p("The best 15 of the ", nrow(s$table), " models that could be estimated, sorted by ",
        strong(c(aicc = "AICc", aic = "AIC", bic = "BIC")[[s$criterion]]), " (smaller is better).")
    })
    output$search_table <- renderTable({
      s <- attr(r()$fit, "search"); req(s)
      head(cbind(Rank = seq_len(nrow(s$table)), s$table), 15)
    })
    output$plot_ts <- renderPlot(plot(r()$y, type = "o", pch = 16, col = "#0f766e", xlab = "Time", ylab = "Demand", main = "Time series plot"))
    output$plot_acf <- renderPlot({
      y <- r()$y; a <- r()$fit$arma; m <- a[5]; dd <- a[6]; DD <- a[7]
      differenced <- dd > 0 || DD > 0
      par(mfrow = if (differenced) c(2, 2) else c(1, 2))
      acf(y,  main = "ACF of the series",  col = "#0f766e", lwd = 2)
      pacf(y, main = "PACF of the series", col = "#0f766e", lwd = 2)
      if (differenced) {
        z <- y
        if (DD > 0) z <- diff(z, lag = m, differences = DD)
        if (dd > 0) z <- diff(z, differences = dd)
        acf(z,  main = "ACF after differencing",  col = "#f59e0b", lwd = 2)
        pacf(z, main = "PACF after differencing", col = "#f59e0b", lwd = 2)
      }
    })
    output$param_table <- renderTable({
      f <- r()$fit; co <- f$coef
      if (length(co) == 0) return(data.frame(Message = "This model has no estimated coefficients."))
      se <- tryCatch(sqrt(diag(f$var.coef)), error = function(e) rep(NA_real_, length(co)))
      if (length(se) != length(co)) se <- rep(NA_real_, length(co))
      tv <- co / se
      data.frame(Parameter = names(co), Estimate = round(co, 4), `Std. error` = round(se, 4),
                 `t value` = round(tv, 4), `p-value` = round(2 * (1 - pnorm(abs(tv))), 4), check.names = FALSE)
    }, digits = 4)
    output$stat_table <- renderTable({
      f <- r()$fit
      data.frame(Statistic = c("sigma^2 (variance of the errors)", "Log likelihood", "AIC", "AICc", "BIC"),
                 Value = round(c(f$sigma2, f$loglik, f$aic, f$aicc, f$bic), 3))
    }, digits = 3)
    output$error_table <- renderTable(fc_error_table(errors()))
    output$plot_fit <- renderPlot({
      plot(r()$y, type = "o", pch = 16, col = "grey30", xlab = "Time", ylab = "Demand", main = "Actual demand and fitted values")
      lines(fitted(r()$fit), col = "#0f766e", lwd = 2)
      legend("topleft", bty = "n", lty = 1, col = c("grey30", "#0f766e"), legend = c("Actual", "Fitted"))
    })
    output$plot_resid <- renderPlot(acf(residuals(r()$fit), main = "ACF of the residuals", col = "#0f766e", lwd = 2))
    output$plot_fc <- renderPlot(plot(r()$fc, main = paste("Forecast from", fc_bj_label(r()$fit, kind)), xlab = "Time", ylab = "Demand"))
    output$fc_table <- renderTable({
      f <- r()$fc
      data.frame(Period = length(r()$y) + seq_along(f$mean), Forecast = round(as.numeric(f$mean), 2),
                 `Low 80%` = round(as.numeric(f$lower[, 1]), 2), `High 80%` = round(as.numeric(f$upper[, 1]), 2),
                 `Low 95%` = round(as.numeric(f$lower[, 2]), 2), `High 95%` = round(as.numeric(f$upper[, 2]), 2),
                 check.names = FALSE)
    })
  })
}

# ============================================================
# BOX-JENKINS: menu
# ============================================================
fc_boxjenkins_ui <- function(id) {
  ns <- NS(id)
  tabsetPanel(
    tabPanel("AR",    fc_bj_ui(ns("ar"),    "AR")),
    tabPanel("MA",    fc_bj_ui(ns("ma"),    "MA")),
    tabPanel("ARMA",  fc_bj_ui(ns("arma"),  "ARMA")),
    tabPanel("ARIMA", fc_bj_ui(ns("arima"), "ARIMA"))
  )
}

fc_boxjenkins_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_bj_server("ar",    "AR")
    fc_bj_server("ma",    "MA")
    fc_bj_server("arma",  "ARMA")
    fc_bj_server("arima", "ARIMA")
  })
}


# ############################################################
# 6. MAIN MENU
# ############################################################

# ============================================================
# MAIN FORECASTING MODULE (app.R calls these two functions)
# ============================================================
forecasting_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fc_css,
    tabsetPanel(
      tabPanel("Stationary Series",
               fc_banner("Stationary Series",
                         "Demand that fluctuates around a stable level: moving averages, exponential smoothing and seasonal factors."),
               fc_stationary_ui(ns("stationary"))),
      tabPanel("Trend Series",
               fc_banner("Trend Series",
                         "Demand that grows or falls over time: Holt's method (double exponential smoothing)."),
               fc_trend_ui(ns("trend"))),
      tabPanel("Seasonal Series",
               fc_banner("Seasonal Series",
                         "Demand with a repeating seasonal pattern: seasonal decomposition with moving averages and Winters' method."),
               fc_seasonal_ui(ns("seasonal"))),
      tabPanel("Box-Jenkins",
               fc_banner("Box-Jenkins",
                         "AR, MA, ARMA and ARIMA models with ACF and PACF plots, parameter estimates and forecasts."),
               fc_boxjenkins_ui(ns("boxjenkins")))
    )
  )
}

forecasting_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fc_stationary_server("stationary")
    fc_trend_server("trend")
    fc_seasonal_server("seasonal")
    fc_boxjenkins_server("boxjenkins")
  })
}