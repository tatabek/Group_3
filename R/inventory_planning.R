# ============================================================
# INVENTORY PLANNING (Assignment 5)
# File location: R/inventory_planning.R
# Functions used by app.R: inventory_planning_ui and inventory_planning_server
#
# CONTENTS
#   1. Shared helpers      CSS, number formatting, time units, input checks, file input,
#                          editable table, common input fields
#   2. ABC analysis        $ volume, cumulative %, classes, Pareto chart
#   3. EOQ and reorder     Q*, costs, R (also when the lead time is longer than a cycle),
#      point               policy table for every item in the list
#   4. EPQ                 production lot size, uptime, downtime, maximum inventory
#   5. Quantity discount   all-units discount with any number of price ranges
#   6. Newsvendor          single period, normal or discrete demand, starting inventory
#   7. Main menu           inventory_planning_ui and inventory_planning_server
#
# NOTATION (Nahmias, Chapters 4 and 5)
#   lambda demand per year, K order / setup cost, h holding cost per unit per year (h = I x c),
#   tau lead time in years, T cycle time = Q / lambda, R reorder point, P production per year,
#   co overage cost, cu underage cost, u starting inventory.
#
# TIME UNITS: demand, production rate and lead time are converted to YEARS before any
# calculation. 1 year = 52 weeks = 12 months = the number of working days given by the user.
#
# No package is needed in addition to the other modules.
# ============================================================
library(shiny)
library(readxl)


# ############################################################
# 1. SHARED HELPERS
# ############################################################

# ---------- Look and feel ----------
inv_css <- tags$style(HTML("
  .inv-banner{background:linear-gradient(120deg,#0f766e,#14b8a6);color:#fff;padding:18px 24px;
              border-radius:12px;margin:14px 0 16px 0;}
  .inv-banner h2{margin:0 0 4px 0;font-size:24px;font-weight:700;}
  .inv-banner p{margin:0;opacity:.92;}
  .inv-note{background:#ecfdf5;border-left:4px solid #14b8a6;padding:8px 12px;margin:8px 0 14px 0;
            border-radius:4px;color:#134e4a;}
  .inv-policy{background:#ecfdf5;border-left:6px solid #0f766e;padding:12px 16px;margin:4px 0 14px 0;
              border-radius:4px;color:#134e4a;font-size:17px;font-weight:600;}
  .inv-warn{background:#fffbeb;border-left:4px solid #f59e0b;padding:8px 12px;margin:8px 0 14px 0;
            border-radius:4px;color:#78350f;}
  .inv-warn ul{margin:4px 0 0 0;padding-left:20px;}
  .inv-h{margin-top:20px;color:#134e4a;font-weight:600;}
  .inv-tbl{overflow-x:auto;}
  .inv-tbl td,.inv-tbl th{text-align:right;} .inv-tbl td:first-child,.inv-tbl th:first-child{text-align:left;}
  .inv-data{background:#f8fafc;border:1px solid #d9e6e4;border-radius:10px;padding:10px 16px 4px 16px;margin-bottom:14px;}
  .inv-grid .form-group{margin-bottom:6px;}
"))

inv_banner <- function(title, subtitle) div(class = "inv-banner", h2(title), p(subtitle))

# ---------- Symbols explained in the guide cards ----------
inv_sym <- list(
  lambda = c("\u03bb", "Demand", "units sold or used per year"),
  K   = c("K", "Order or setup cost", "cost of placing one order (or preparing one production run), whatever its size"),
  h   = c("h", "Holding cost", "cost of keeping one unit in stock for one year: storage, insurance, tied-up money"),
  I   = c("I", "Interest rate", "yearly cost of tied-up money and storage, in % of the unit cost. h = I x c"),
  c   = c("c", "Unit cost", "price you pay for one unit"),
  Q   = c("Q*", "Order quantity", "how many units to order (or produce) each time. EOQ = economic order quantity"),
  T   = c("T", "Cycle time", "time between two orders or runs"),
  tau = c("\u03c4", "Lead time", "time between placing an order and receiving it"),
  R   = c("R", "Reorder point", "stock level at which the next order is placed"),
  P   = c("P", "Production rate", "units you can produce per year. It must be larger than the demand"),
  h1  = c("h'", "Adjusted holding cost", "smaller than h, because stock builds up slowly while you also sell"),
  T1  = c("T\u2081", "Uptime", "part of the cycle in which you produce"),
  T2  = c("T\u2082", "Downtime", "part of the cycle in which you only sell from stock"),
  H   = c("H", "Maximum inventory", "highest stock level, reached at the end of a run"),
  r   = c("r", "Selling price", "price you get for one unit"),
  v   = c("v", "Salvage value", "what you still get for a unit that is left over"),
  g   = c("g", "Penalty cost", "extra loss when a customer finds no stock, for example lost goodwill"),
  co  = c("c\u2092", "Overage cost", "loss for one unit too many: c \u2013 v"),
  cu  = c("c\u1d64", "Underage cost", "loss for one unit too few: r \u2013 c + g"),
  CR  = c("CR", "Critical ratio", "underage / (underage + overage): the best probability of meeting all demand"),
  u   = c("u", "Starting inventory", "units you already have")
)
inv_symbols <- function(...) unname(inv_sym[c(...)])

# ---------- Formatting ----------
# Thousands separators, trailing zeros removed; numbers below 1 keep 4 decimals
inv_num <- function(x, digits = 2) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (is.infinite(v)) return("no limit")
    d <- if (digits >= 2 && v != 0 && abs(v) < 1) max(digits, 4) else digits
    s <- formatC(round(v, d) + 0, format = "f", digits = d, big.mark = ",")
    if (grepl(".", s, fixed = TRUE)) s <- sub("\\.?0+$", "", s)
    s
  }, character(1), USE.NAMES = FALSE)
}

# Formats every numeric column of a data frame
inv_display <- function(df) {
  for (j in seq_along(df)) if (is.numeric(df[[j]])) df[[j]] <- inv_num(df[[j]])
  df
}

# "1 unit", "200 units"
inv_units <- function(n) paste(inv_num(n), if (isTRUE(all.equal(n, 1))) "unit" else "units")

# Round up to whole units (allow floating-point error at integer values)
inv_ceil <- function(x) {
  nearest <- round(x)
  tol <- pmin(1e-6, 8 * .Machine$double.eps * pmax(1, abs(x)))
  ifelse(nearest > 0 & abs(x - nearest) <= tol, nearest, ceiling(x))
}

# ---------- Time units ----------
inv_time_units <- c("day" = "day", "week" = "week", "month" = "month", "year" = "year")

# How many of this time unit are in one year (wd = working days per year)
inv_per_year <- function(unit, wd) unname(c(day = wd, week = 52, month = 12, year = 1)[unit])

# Picks a readable unit for a duration given in years
inv_pick_unit <- function(years, wd) {
  if (years * wd < 10) "working days" else if (years * 52 < 9) "weeks"
  else if (years * 12 < 24) "months" else "years"
}
inv_unit_factor <- function(label, wd) {
  unname(c(`working days` = wd, weeks = 52, months = 12, years = 1)[label])
}
inv_duration <- function(years, wd) {
  u <- inv_pick_unit(years, wd)
  v <- inv_num(years * inv_unit_factor(u, wd), 1)
  if (v == "1") u <- sub("s$", "", u)
  paste(v, u)
}

# ---------- Input checks ----------
# Returns a message, or NULL when the value is fine
inv_check <- function(x, label, zero_ok = FALSE) {
  if (is.null(x) || length(x) != 1 || is.na(x) || !is.finite(x)) return(paste0(label, " is missing."))
  if (x < 0) return(paste0(label, " cannot be negative."))
  if (x == 0 && !zero_ok) return(paste0(label, " must be greater than zero."))
  NULL
}

inv_warn_box <- function(msgs) {
  if (length(msgs) == 0) return(NULL)
  div(class = "inv-warn", strong("Please check the inputs:"), tags$ul(lapply(msgs, tags$li)))
}

# ---------- Reading csv / xlsx files ----------
# Text to numbers. dec = decimal mark of the file ("." or ","). The other mark is treated as a
# thousands separator only if every value that contains it looks like 1,200 or 12,500,000.
inv_to_num <- function(x, dec = ".") {
  if (is.numeric(x)) return(as.numeric(x))
  s <- gsub("[[:space:]\u00a0$\u20ac\u20ba%]", "", as.character(x))
  th <- if (dec == ".") "," else "."
  has <- !is.na(s) & grepl(th, s, fixed = TRUE)
  if (any(has)) {
    e <- if (th == ",") "," else "\\."
    is_th <- all(grepl(paste0("^-?[1-9][0-9]{0,2}(", e, "[0-9]{3})+([^0-9][0-9]+)?$"), s[has]))
    if (is_th) s <- gsub(th, "", s, fixed = TRUE)
  }
  suppressWarnings(as.numeric(sub(",", ".", s, fixed = TRUE)))
}

# Returns list(df = data frame of text / numbers, dec = decimal mark)
inv_read_table <- function(path, name) {
  tryCatch(inv_read_raw(path, name), error = function(e)
    stop("The file could not be read. Please upload a .csv, .xls or .xlsx file with column names in the first row.", call. = FALSE))
}

inv_read_raw <- function(path, name) {
  if (grepl("\\.xlsx?$", name, ignore.case = TRUE)) {
    return(list(df = as.data.frame(read_excel(path)), dec = "."))
  }
  if (!grepl("\\.(csv|txt)$", name, ignore.case = TRUE)) stop("Please upload a .csv, .xls or .xlsx file.")
  first <- readLines(path, n = 1, warn = FALSE)
  count <- function(ch) lengths(regmatches(first, gregexpr(ch, first, fixed = TRUE)))
  sep <- c(",", ";", "\t")[which.max(c(count(","), count(";"), count("\t")))]
  df <- read.csv(path, sep = sep, check.names = FALSE, colClasses = "character",
                 na.strings = c("", "NA"), fileEncoding = "UTF-8-BOM", strip.white = TRUE)
  list(df = df, dec = if (sep == ",") "." else ",")
}

# ---------- Item list ----------
# Sample list: the 15 items of the lecture example, with the data the other tabs need
inv_sample_items <- data.frame(
  `Item code` = as.character(101:115),
  `Annual demand` = c(320, 250, 500, 500, 800, 1500, 400, 400, 500, 1000, 750, 300, 350, 600, 900),
  `Unit cost` = c(3, 2, 1.5, 4, 4, 11, 2.5, 1.5, 1, 12.5, 3, 2, 2.5, 2, 5),
  `Order cost` = c(10, 10, 12, 15, 15, 45, 10, 10, 8, 40, 20, 10, 10, 12, 25),
  `Interest rate (%)` = rep(25, 15),
  `Lead time (days)` = c(5, 5, 10, 10, 8, 15, 5, 7, 5, 100, 10, 5, 7, 5, 12),
  `Production rate (per year)` = c(2000, 2000, 2500, 3000, 4000, 6000, 2000, 2000, 2500, 5000,
                                   3500, 2000, 2000, 3000, 4500),
  `Selling price` = c(5, 3.5, 2.5, 7, 6.5, 18, 4, 2.5, 2, 20, 5, 3.5, 4, 3.5, 8),
  `Salvage value` = c(1, 0.5, 0.5, 1.5, 1, 4, 1, 0.5, 0.25, 5, 1, 0.5, 1, 0.5, 2),
  check.names = FALSE, stringsAsFactors = FALSE
)

# Recognises the columns by their names. Only item code, annual demand and unit cost are
# required; the other columns are optional and are used by the single-item tabs.
inv_parse_items <- function(tab) {
  df <- tab$df
  cols <- names(df)
  used <- character(0)
  find <- function(pattern, exclude = NULL) {
    hit <- cols[grepl(pattern, cols, ignore.case = TRUE) & !(cols %in% used)]
    if (!is.null(exclude)) hit <- hit[!grepl(exclude, hit, ignore.case = TRUE)]
    if (length(hit) == 0) return(NA_character_)
    used <<- c(used, hit[1])
    hit[1]
  }
  col <- list()
  col$K       <- find("order(ing)? ?cost|set-?up|^k$")
  col$h       <- find("holding|carrying|^h$")
  col$I       <- find("interest|^i( ?\\(?%\\)?)?$")
  col$lead    <- find("lead")
  col$P       <- find("production|^p$")
  col$salvage <- find("salvage")
  col$price   <- find("selling|sales? price|^price$")
  col$cost    <- find("unit ?(cost|price|value)|cost per unit|^cost$|^c$")
  col$demand  <- find("demand|usage", exclude = "std|dev|mean")
  col$code    <- find("item|code|sku|product|part|name|^no$|^id$")

  miss <- c(code = "item code", demand = "annual demand", cost = "unit cost")
  miss <- miss[is.na(unlist(col[names(miss)]))]
  if (length(miss)) {
    stop(paste0("The file has no column for: ", paste(miss, collapse = ", "),
                ". Name the columns 'Item code', 'Annual demand' and 'Unit cost'."))
  }
  df <- df[rowSums(!is.na(df)) > 0, , drop = FALSE]                     # drop empty rows
  if (nrow(df) == 0) stop("The file has no rows.")
  num <- function(k) if (is.na(col[[k]])) rep(NA_real_, nrow(df)) else inv_to_num(df[[col[[k]]]], tab$dec)
  out <- data.frame(code = trimws(as.character(df[[col$code]])), demand = num("demand"), cost = num("cost"),
                    K = num("K"), h = num("h"), I = num("I"), lead = num("lead"), P = num("P"),
                    price = num("price"), salvage = num("salvage"), stringsAsFactors = FALSE)
  out$code[is.na(out$code) | out$code == ""] <- paste("Row", which(is.na(out$code) | out$code == ""))
  # 25, "25%" and 0.25 all mean 25%. Excel stores a cell formatted as 25% as 0.25, also under a "(%)" header.
  # Cells written with a % sign are never changed; under a "(%)" header a 1 means 1%.
  if (!is.na(col$I)) {
    raw_rate <- df[[col$I]]
    idx <- !grepl("%", as.character(raw_rate), fixed = TRUE) & !is.na(out$I)
    top <- if (any(idx)) max(abs(out$I[idx])) else Inf
    if (top < 1 || (top == 1 && !grepl("%", col$I, fixed = TRUE))) out$I[idx] <- out$I[idx] * 100
  }
  unit_of <- function(k, default) {
    if (is.na(col[[k]])) return(default)
    for (u in inv_time_units) if (grepl(u, col[[k]], ignore.case = TRUE)) return(u)
    default
  }
  list(items = out, has = !is.na(unlist(col)), lead_unit = unit_of("lead", "day"),
       P_unit = unit_of("P", "year"))
}

# Problems in the demand and cost columns, with the names of the items
inv_item_problems <- function(it) {
  show <- function(i) {
    x <- it$code[i]
    paste0(paste(head(x, 5), collapse = ", "), if (length(x) > 5) paste(" and", length(x) - 5, "more"))
  }
  msgs <- character(0)
  for (k in c("demand", "cost")) {
    lab <- if (k == "demand") "Annual demand" else "Unit cost"
    na <- which(is.na(it[[k]])); neg <- which(!is.na(it[[k]]) & it[[k]] < 0)
    if (length(na))  msgs <- c(msgs, paste0(lab, " is missing or not a number for: ", show(na), "."))
    if (length(neg)) msgs <- c(msgs, paste0(lab, " is negative for: ", show(neg), "."))
  }
  dup <- unique(it$code[duplicated(it$code)])
  if (length(dup)) msgs <- c(msgs, paste0("These item codes appear more than once: ",
                                          paste(head(dup, 5), collapse = ", "), "."))
  if (length(msgs) == 0 && sum(it$demand * it$cost) <= 0) msgs <- "The total annual $ volume is zero."
  msgs
}

# ---------- Editable table with any number of rows ----------
# cols: named vector id = label. Returns a reactive data frame.
inv_grid_ui <- function(id) {
  ns <- NS(id)
  div(class = "inv-grid", uiOutput(ns("rows")),
      actionButton(ns("add"), "Add row", class = "btn-default btn-sm"),
      actionButton(ns("del"), "Remove last row", class = "btn-default btn-sm"),
      actionButton(ns("reset"), "Reset sample", class = "btn-default btn-sm"))
}

inv_grid_server <- function(id, sample_df, cols, next_row, min_rows = 1, loaded = reactive(NULL)) {
  moduleServer(id, function(input, output, session) {
    # every new version of the table gets new input ids, so old values can never come back
    rv <- reactiveValues(df = sample_df, gen = 1L)
    cell <- function(gen, k, i) paste0(k, "_", gen, "_", i)
    current <- function() {
      df <- rv$df
      for (k in names(cols)) for (i in seq_len(nrow(df))) {
        v <- input[[cell(rv$gen, k, i)]]
        if (!is.null(v)) df[[k]][i] <- as.numeric(v)
      }
      df
    }
    set <- function(df) { rownames(df) <- NULL; rv$df <- df; rv$gen <- rv$gen + 1L }
    observeEvent(input$add,   { df <- current(); set(rbind(df, next_row(df))) })
    observeEvent(input$del,   { df <- current(); if (nrow(df) > min_rows) set(df[-nrow(df), , drop = FALSE]) })
    observeEvent(input$reset, set(sample_df))
    observeEvent(loaded(),    set(loaded()))
    output$rows <- renderUI({
      df <- rv$df; gen <- rv$gen
      tagList(
        fluidRow(lapply(cols, function(l) column(12 / length(cols), tags$label(l)))),
        lapply(seq_len(nrow(df)), function(i) {
          fluidRow(lapply(names(cols), function(k) {
            column(12 / length(cols), numericInput(session$ns(cell(gen, k, i)), NULL, value = df[[k]][i]))
          }))
        }))
    })
    reactive(current())
  })
}

# ---------- Input fields shared by the single-item tabs ----------
inv_item_ui <- function(ns) {
  tagList(step_h(1, "Item"),
          selectInput(ns("item"), lab("Fill in from the item list", "Choose an item of the list above to fill in the fields below, or type the values yourself."),
                      choices = c("Type the values myself" = "")), uiOutput(ns("item_note")))
}

inv_rate_ui <- function(ns, id, label, help, value, unit) {
  fluidRow(column(7, numericInput(ns(id), lab(label, help), value = value, min = 0)),
           column(5, selectInput(ns(paste0(id, "_unit")), "units per", choices = inv_time_units, selected = unit)))
}

inv_lead_ui <- function(ns, value, unit) {
  fluidRow(column(7, numericInput(ns("lead"), lab("Lead time (\u03c4)", "Time between placing an order and receiving it."), value = value, min = 0)),
           column(5, selectInput(ns("lead_unit"), "in",
                                 choices = c("days" = "day", "weeks" = "week", "months" = "month", "years" = "year"),
                                 selected = unit)))
}

inv_hold_ui <- function(ns, mode, h, I, c = NULL) {
  tagList(
    radioButtons(ns("h_mode"), lab("Holding cost (h)", "Cost of keeping one unit in stock for one year: storage, insurance and the money tied up in it."),
                 choices = c("I know the cost per unit" = "direct", "Calculate it from an interest rate (h = I x c)" = "ic"),
                 selected = mode),
    conditionalPanel("input.h_mode == 'direct'", ns = ns,
                     numericInput(ns("h"), "Holding cost per unit per year (h)", value = h, min = 0)),
    conditionalPanel("input.h_mode == 'ic'", ns = ns,
                     numericInput(ns("I"), lab("Annual interest rate (I), in %", "Yearly cost of tied-up money, storage and insurance as a percentage of the unit cost. 20 to 30% is typical."), value = I, min = 0)),
    if (!is.null(c)) numericInput(ns("c"), lab("Unit cost (c)", "Price or production cost of one unit. If you enter the holding cost yourself, this field may stay empty."), value = c, min = 0)
  )
}

# Fills the input fields of a tab with the data of the chosen item. All fields stay editable.
# map: c(input id = column of the item list)
inv_item_server <- function(input, output, session, data, map) {
  labels <- c(demand = "annual demand", cost = "unit cost", K = "order / setup cost", hold = "holding cost or interest rate",
              lead = "lead time", P = "production rate", price = "selling price", salvage = "salvage value")
  observeEvent(data(), {
    it <- data()$items
    updateSelectInput(session, "item", selected = "",
                      choices = c("Type the values myself" = "", if (!is.null(it)) setNames(it$code, paste("Item", it$code))))
  })
  observeEvent(input$item, {
    it <- data()$items
    req(input$item, !is.null(it))
    row <- it[match(input$item, it$code), ]
    has <- data()$has
    for (id in names(map)) {
      k <- map[[id]]
      if (k == "hold") {
        if (has[["h"]] && !is.na(row$h)) {
          updateRadioButtons(session, "h_mode", selected = "direct")
          updateNumericInput(session, "h", value = row$h)
        } else if (has[["I"]]) {
          updateRadioButtons(session, "h_mode", selected = "ic")
          updateNumericInput(session, "I", value = row$I)
        }
      } else if (has[[k]]) {
        updateNumericInput(session, id, value = row[[k]])
        if (k == "demand") updateSelectInput(session, "demand_unit", selected = "year")
        if (k == "P")      updateSelectInput(session, "P_unit", selected = data()$P_unit)
        if (k == "lead")   updateSelectInput(session, "lead_unit", selected = data()$lead_unit)
      }
    }
  })
  output$item_note <- renderUI({
    req(input$item)
    has <- data()$has
    miss <- unname(Filter(function(k) if (k == "hold") !(has[["h"]] || has[["I"]]) else !has[[k]], unlist(map)))
    if (length(miss) == 0) return(helpText("The fields below were filled in from the item list; you can still edit them."))
    div(class = "inv-warn", paste0("The item list has no column for: ", paste(labels[miss], collapse = ", "),
                                   ". Enter it below; the value shown there does not belong to this item."))
  })
}

# Reads demand, holding cost and lead time, checks them and converts them to years.
# Returns list(msgs, lambda, K, h, I, c, tau). need: which of the fields the tab has.
inv_read_common <- function(input, wd, need_c = TRUE, need_lead = TRUE, K_label = "Order cost K") {
  m <- inv_check(wd, "Working days per year")
  if (is.null(m) && wd > 366) m <- "Working days per year cannot be more than 366."
  m <- c(m, inv_check(input$demand, "Demand"), inv_check(input$K, K_label))
  if (need_lead) m <- c(m, inv_check(input$lead, "Lead time", zero_ok = TRUE))
  h <- NA_real_; I <- NA_real_; cost <- NA_real_
  if (need_c && !is.null(input$c) && !is.na(input$c)) {
    m <- c(m, inv_check(input$c, "Unit cost c", zero_ok = input$h_mode == "direct"))
    cost <- input$c
  }
  if (input$h_mode == "direct") {
    m <- c(m, inv_check(input$h, "Holding cost h"))
    h <- input$h
  } else {
    m <- c(m, inv_check(input$I, "Interest rate I"))
    if (need_c && is.na(cost)) m <- c(m, "Unit cost c is missing. It is needed to compute h = I x c.")
    I <- input$I / 100
    h <- I * cost
  }
  ok <- length(m) == 0
  list(msgs = m, K = input$K, h = h, I = I, c = cost, wd = wd,
       lambda = if (ok) input$demand * inv_per_year(input$demand_unit, wd) else NA_real_,
       tau = if (ok && need_lead) input$lead / inv_per_year(input$lead_unit, wd) else 0)
}

# ---------- Result area shared by the single-item tabs ----------
# Recommendation, key numbers, plot, details, download button
inv_result_ui <- function(ns, guide, extra = NULL, plot_height = "360px", table_title = "Details") {
  result_panel(
    ns, guide,
    uiOutput(ns("policy")), uiOutput(ns("cards")),
    plotOutput(ns("plot"), height = plot_height),
    extra,
    h4(class = "inv-h", table_title),
    div(class = "inv-tbl", tableOutput(ns("table"))),
    downloadButton(ns("download"), "Download this table (.csv)", class = "btn-sm")
  )
}

inv_download <- function(name, df) {
  downloadHandler(filename = function() paste0(name, ".csv"),
                  content = function(file) {
                    out <- df()
                    for (j in seq_along(out)) if (is.numeric(out[[j]])) out[[j]] <- round(out[[j]], 4)
                    write.csv(out, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
                  })
}

# sentence, cards, table: reactives; name: file name of the download
inv_result_server <- function(output, sentence, cards, table, name) {
  output$policy <- renderUI(answer(sentence()))
  output$cards <- renderUI(kpis(cards()))
  output$table <- renderTable(inv_display(table()))
  output$download <- inv_download(name, table)
}

# Stops the calculation and shows the messages when there are problems in the inputs
inv_stop_if <- function(msgs) validate(need(length(msgs) == 0, paste(msgs, collapse = "\n")))


# ############################################################
# 2. ABC ANALYSIS
# ############################################################

# Items are sorted by annual $ volume. An item is in class A while the cumulative % is not above
# the A limit, in class B while it is not above the B limit, otherwise in class C.
# The class can move only one step at a time: the largest item is always in class A, and an item
# that jumps over the whole B range is still a B item.
inv_abc <- function(code, demand, cost, limA = 80, limB = 95) {
  vol <- demand * cost
  o <- order(-vol)
  share <- 100 * vol[o] / sum(vol)
  cum <- cumsum(share)
  raw <- ifelse(cum <= limA + 1e-9, 1L, ifelse(cum <= limB + 1e-9, 2L, 3L))
  cls <- integer(length(raw)); prev <- 0L
  for (i in seq_along(raw)) { cls[i] <- min(raw[i], prev + 1L); prev <- cls[i] }
  data.frame(Rank = seq_along(o), `Item code` = code[o], `Annual demand` = demand[o], `Unit cost` = cost[o],
             `Annual $ volume` = vol[o], `% of total` = share, `Cumulative %` = cum,
             Class = c("A", "B", "C")[cls], check.names = FALSE, stringsAsFactors = FALSE)
}

inv_abc_summary <- function(tab) {
  do.call(rbind, lapply(c("A", "B", "C"), function(k) {
    s <- tab[tab$Class == k, ]
    data.frame(Class = k, Items = nrow(s), `% of items` = 100 * nrow(s) / nrow(tab),
               `Annual $ volume` = sum(s[["Annual $ volume"]]), `% of $ volume` = sum(s[["% of total"]]),
               check.names = FALSE)
  }))
}

inv_abc_cols <- c(A = "#0f766e", B = "#f59e0b", C = "#94a3b8")

inv_plot_pareto <- function(tab, limA, limB) {
  op <- par(mar = c(6, 5, 3, 5)); on.exit(par(op))
  v <- tab[["Annual $ volume"]]
  many <- nrow(tab) > 40
  bp <- barplot(v, col = inv_abc_cols[tab$Class], border = NA, names.arg = if (many) NULL else tab[["Item code"]],
                las = 2, ylim = c(0, max(v) * 1.08), ylab = "", yaxt = "n", main = "Pareto chart")
  axis(2, at = pretty(c(0, v)), labels = format(pretty(c(0, v)), big.mark = ",", scientific = FALSE), las = 1, cex.axis = 0.85)
  mtext("Annual $ volume", side = 2, line = 4)
  mtext(if (many) "Items, from the largest to the smallest $ volume" else "Item code", side = 1, line = 4.5)
  k <- max(v) * 1.0 / 100
  lines(bp, tab[["Cumulative %"]] * k, type = if (many) "l" else "o", pch = 19, lwd = 2, col = "#1e293b")
  abline(h = c(limA, limB) * k, lty = 2, col = inv_abc_cols[c("A", "B")])
  axis(4, at = seq(0, 100, 20) * k, labels = paste0(seq(0, 100, 20), "%"), las = 1)
  mtext("Cumulative % of $ volume", side = 4, line = 3.5)
  legend("right", inset = 0.02, bg = "white", box.col = "#e2e8f0", fill = c(inv_abc_cols, NA), border = NA,
         lty = c(NA, NA, NA, 1), lwd = c(NA, NA, NA, 2), col = c(NA, NA, NA, "#1e293b"),
         legend = c("Class A", "Class B", "Class C", "Cumulative %"))
}

inv_abc_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      step_h(1, "Items"),
      p("The items come from the item list above."),
      step_h(2, "Limits of the classes"),
      numericInput(ns("limA"), lab("Class A: up to this % of the total value", "The most valuable items that together make up this share of the yearly value. 80% is common."), value = 80, min = 1, max = 99),
      numericInput(ns("limB"), lab("Class B: up to this % of the total value", "The next items, up to this share. All the others are class C. 95% is common."), value = 95, min = 1, max = 100),
      run_ui(ns)
    ),
    mainPanel(
      width = 8,
      inv_result_ui(ns, guide("Which items deserve most of our attention?",
                              "A few items usually make up most of the money spent. ABC analysis finds them, so you can control them closely and keep simple rules for the rest.",
                              list("Use the sample list or upload your own items above.", "Keep the limits 80% and 95% or change them.", "Press Run."),
                              list(c("A", "Class A", "few items with most of the value: control them closely"),
                                   c("B", "Class B", "items in between: normal control"),
                                   c("C", "Class C", "many items with little value: simple rules, larger stocks"),
                                   c("$", "Annual $ volume", "annual demand x unit cost of an item"),
                                   c("\u03a3%", "Cumulative %", "share of the total value, added up from the most valuable item"))),
                    plot_height = "420px", table_title = "Class of every item",
                    extra = tagList(h4(class = "inv-h", "Summary by class"),
                                    div(class = "inv-tbl", tableOutput(ns("summary")))))
    )
  )
}

inv_abc_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    r <- eventReactive(input$run, {
      d <- data()
      inv_stop_if(d$error)
      a <- input$limA; b <- input$limB
      m <- c(inv_item_problems(d$items), inv_check(a, "The limit of class A"), inv_check(b, "The limit of class B"))
      if (is.null(inv_check(a, "")) && is.null(inv_check(b, "")) && (a >= b || b > 100)) {
        m <- c(m, "The limits must be in increasing order and not above 100%.")
      }
      inv_stop_if(m)
      list(tab = inv_abc(d$items$code, d$items$demand, d$items$cost, a, b), a = a, b = b)
    })
    run_server(input, output, r, extra = data)
    s <- reactive(inv_abc_summary(r()$tab))
    sentence <- reactive(sprintf("Control class A most closely: %s of %s items (%s%%) make up %s%% of the annual $ volume.",
                                 s()$Items[1], nrow(r()$tab), inv_num(s()[["% of items"]][1], 1), inv_num(s()[["% of $ volume"]][1], 1)))
    cards <- reactive(setNames(paste(s()$Items, "items"), paste0("Class ", s()$Class, " (", inv_num(s()[["% of $ volume"]], 1), "% of the value)")))
    inv_result_server(output, sentence, cards, reactive(r()$tab), "abc_analysis")
    output$summary <- renderTable(inv_display(s()))
    output$plot <- renderPlot(inv_plot_pareto(r()$tab, r()$a, r()$b))
  })
}


# ############################################################
# 3. EOQ AND REORDER POINT
# ############################################################

# Everything that follows from using lot size Q (time in years).
# When the lead time is longer than the cycle, n full cycles are covered by orders that are
# already on the way, so R = lambda * tau - n * Q.
inv_policy <- function(Q, lambda, K, h, tau) {
  ltd <- lambda * tau
  n <- floor(ltd / Q)
  if (abs(ltd - (n + 1) * Q) <= min(1e-6, 8 * .Machine$double.eps * abs(ltd))) n <- n + 1
  R <- ltd - n * Q
  if (abs(R) <= min(1e-6, 8 * .Machine$double.eps * abs(ltd))) R <- 0
  list(Q = Q, orders = lambda / Q, T = Q / lambda, order_cost = K * lambda / Q, hold_cost = h * Q / 2,
       total = K * lambda / Q + h * Q / 2, ltd = ltd, onway = n, R = R)
}

inv_eoq <- function(lambda, K, h, tau = 0) {
  Q <- sqrt(2 * K * lambda / h)
  exact <- inv_policy(Q, lambda, K, h, tau)
  used <- inv_policy(inv_ceil(Q), lambda, K, h, tau)
  used$R_exact <- used$R
  used$R <- inv_ceil(used$R)
  list(exact = exact, used = used)
}

inv_eoq_table <- function(r, p) {
  row <- function(label, f) data.frame(Measure = label, `Exact optimum` = f(r$exact), `Rounded policy (used)` = f(r$used),
                                       check.names = FALSE)
  out <- rbind(
    row("Order quantity Q (units)", function(x) x$Q),
    row("Number of orders per year", function(x) x$orders),
    row("Time between orders (weeks)", function(x) x$T * 52),
    row("Time between orders (working days)", function(x) x$T * p$wd),
    row("Annual ordering cost", function(x) x$order_cost),
    row("Annual holding cost", function(x) x$hold_cost),
    row("Annual ordering + holding cost", function(x) x$total),
    row("Demand during the lead time (units)", function(x) x$ltd),
    row("Orders already on the way when ordering", function(x) x$onway),
    row("Reorder point R (units on the shelf)", function(x) x$R)
  )
  if (!is.na(p$c) && p$c > 0) {
    out <- rbind(out, row("Annual purchase cost", function(x) p$lambda * p$c),
                 row("Total annual cost including purchases", function(x) x$total + p$lambda * p$c))
  }
  out
}

# "Order 200 units when the stock falls to 75 units; this happens about every 4 weeks."
inv_order_sentence <- function(u, wd) {
  s <- if (u$R == 0) sprintf("Order %s when the stock reaches zero; this happens about every %s.", inv_units(u$Q), inv_duration(u$T, wd))
  else sprintf("Order %s when the stock falls to %s; this happens about every %s.", inv_units(u$Q), inv_units(u$R), inv_duration(u$T, wd))
  if (u$onway > 0) s <- paste(s, sprintf("At that moment %s earlier %s (%s) %s already on the way.", inv_num(u$onway),
                                         if (u$onway == 1) "order" else "orders", inv_units(u$onway * u$Q),
                                         if (u$onway == 1) "is" else "are"))
  s
}

# Sawtooth of the rounded policy with order points and (if it fits) the lead time of the first order
inv_plot_eoq <- function(u, tau, wd) {
  unit <- inv_pick_unit(u$T, wd); f <- inv_unit_factor(unit, wd)
  Tt <- u$T * f
  nc <- min(max(4, u$onway + 3), 14)
  R <- u$R_exact
  k <- 0:(nc - 1)
  plot(NA, xlim = c(0, nc * Tt), ylim = c(0, u$Q * 1.22), xlab = paste0("Time (", unit, ")"), ylab = "Units on hand",
       main = "Inventory level over time (rounded policy)", yaxs = "i")
  grid(nx = NA, ny = NULL)
  lines(as.vector(rbind(k, k + 1)) * Tt, rep(c(u$Q, 0), nc), lwd = 2.5, col = "#0f766e")
  if (tau > 0) {
    abline(h = u$R, lty = 2, col = "#f59e0b", lwd = 1.5)
    t0 <- (u$Q - R) / u$Q * Tt
    points(k * Tt + t0, rep(R, nc), pch = 21, bg = "#f59e0b", col = "white", cex = 1.6, xpd = NA)
    arrive <- (u$onway + 1) * Tt                                   # arrival of the order placed at t0
    if (arrive <= nc * Tt + 1e-9) {
      y <- u$Q * 1.07
      segments(t0, R, t0, y, lty = 3, col = "#475569"); segments(arrive, 0, arrive, y, lty = 3, col = "#475569")
      arrows(t0, y, arrive, y, length = 0.08, code = 3, col = "#475569")
      text((t0 + arrive) / 2, y, "lead time of the first order", pos = 3, cex = 0.85, col = "#475569")
    }
  }
  legend("topright", bty = "n", horiz = TRUE, cex = 0.9, lty = c(1, 2, NA), lwd = c(2.5, 1.5, NA), pch = c(NA, NA, 21),
         pt.bg = c(NA, NA, "#f59e0b"), col = c("#0f766e", "#f59e0b", "grey60"),
         legend = c("Inventory", paste("R =", inv_num(u$R)), "Order placed"))
}

# EOQ policy of every item in the list. Items with missing data get a note instead of a policy.
inv_policy_table <- function(d, wd) {
  it <- d$items
  rows <- lapply(seq_len(nrow(it)), function(i) {
    x <- it[i, ]
    h <- if (!is.na(x$h)) x$h else x$I / 100 * x$cost
    m <- c(inv_check(x$demand, "Annual demand"), inv_check(x$K, "Order cost"), inv_check(h, "Holding cost"),
           inv_check(x$lead, "Lead time", zero_ok = TRUE))
    u <- if (length(m) == 0) inv_eoq(x$demand, x$K, h, x$lead / inv_per_year(d$lead_unit, wd))$used else NULL
    g <- function(k) if (is.null(u)) NA_real_ else u[[k]]
    data.frame(`Item code` = x$code, `Annual demand` = x$demand, `Order quantity Q` = g("Q"), `Reorder point R` = g("R"),
               `Orders on the way` = g("onway"), `Orders per year` = g("orders"), `Weeks between orders` = g("T") * 52,
               `Ordering cost` = g("order_cost"), `Holding cost` = g("hold_cost"), `Annual cost` = g("total"),
               Note = paste(m, collapse = " "), check.names = FALSE, stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  if (all(out$Note == "")) out$Note <- NULL
  out
}

inv_eoq_ui <- function(id) {
  ns <- NS(id)
  g_all <- guide("What is the best order policy for each of our items?",
                 "Calculates the order quantity and the reorder point of every item in the item list above, in one table.",
                 list("The item list needs the order cost, the lead time and the holding cost or the interest rate.", "Press Calculate all items."),
                 inv_symbols("Q", "R", "T"))
  tabsetPanel(
    tabPanel("Single item", br(), sidebarLayout(
      sidebarPanel(
        width = 4,
        inv_item_ui(ns),
        inv_rate_ui(ns, "demand", "Demand (\u03bb)", "Units sold or used in the chosen time unit.", 3120, "year"),
        step_h(2, "Costs"),
        numericInput(ns("K"), lab("Cost of one order (K)", "Paid for every order, whatever its size: paperwork, transport, receiving."), value = 30, min = 0),
        inv_hold_ui(ns, "ic", h = 20, I = 25, c = 80),
        step_h(3, "Supplier"),
        inv_lead_ui(ns, 2, "week"),
        run_ui(ns)
      ),
      mainPanel(width = 8, inv_result_ui(ns, guide(
        "How much should we order, and when?",
        "Large orders mean few orders but much stock, small orders the opposite. The EOQ is the quantity with the smallest total cost. Use it for items with a steady demand.",
        list("Choose an item of the list or type the values.", "Enter the cost of one order and the holding cost.", "Press Run."),
        inv_symbols("lambda", "K", "h", "I", "c", "tau", "Q", "R", "T"))))
    )),
    tabPanel("Policy table for all items", br(),
             div(style = "max-width:300px;margin-bottom:14px;", actionButton(ns("all_run"), "\u25b6 Calculate all items", class = "btn-run", width = "100%")),
             result_panel(ns, g_all, id = "all_run",
                          div(class = "inv-tbl", tableOutput(ns("all_table"))),
                          downloadButton(ns("all_download"), "Download this table (.csv)", class = "btn-sm")))
  )
}

inv_eoq_server <- function(id, data, wd) {
  moduleServer(id, function(input, output, session) {
    inv_item_server(input, output, session, data, c(demand = "demand", K = "K", c = "cost", hold = "hold", lead = "lead"))
    r <- eventReactive(input$run, {
      p <- inv_read_common(input, wd())
      inv_stop_if(p$msgs)
      c(inv_eoq(p$lambda, p$K, p$h, p$tau), list(p = p))
    })
    run_server(input, output, r, extra = wd)
    cards <- reactive({
      u <- r()$used
      c("Order quantity (Q)" = inv_units(u$Q), "Reorder point (R)" = inv_units(u$R), "Time between orders" = inv_duration(u$T, r()$p$wd),
        "Ordering + holding cost per year" = inv_num(u$total))
    })
    inv_result_server(output, reactive(inv_order_sentence(r()$used, r()$p$wd)), cards,
                      reactive(inv_eoq_table(r(), r()$p)), "eoq_policy")
    output$plot <- renderPlot(inv_plot_eoq(r()$used, r()$p$tau, r()$p$wd))

    all <- eventReactive(input$all_run, {
      d <- data()
      inv_stop_if(c(d$error, inv_check(wd(), "Working days per year")))
      inv_policy_table(d, wd())
    })
    run_server(input, output, all, id = "all_run", inputs = "^$", extra = reactive(list(data(), wd())))
    output$all_table <- renderTable(inv_display(all()))
    output$all_download <- inv_download("policy_table_all_items", all)
  })
}


# ############################################################
# 4. PRODUCTION LOT SIZE (EPQ)
# ############################################################

inv_epq <- function(lambda, P, K, h) {
  h1 <- h * (1 - lambda / P)                        # modified holding cost h'
  f <- function(Q) list(Q = Q, T = Q / lambda, T1 = Q / P, T2 = Q / lambda - Q / P, H = Q * (1 - lambda / P),
                        runs = lambda / Q, setup_cost = K * lambda / Q, hold_cost = h1 * Q / 2,
                        total = K * lambda / Q + h1 * Q / 2)
  Q <- sqrt(2 * K * lambda / h1)
  list(h1 = h1, exact = f(Q), used = f(inv_ceil(Q)))
}

inv_epq_table <- function(r, p) {
  row <- function(label, f) data.frame(Measure = label, `Exact optimum` = f(r$exact), `Rounded policy (used)` = f(r$used),
                                       check.names = FALSE)
  out <- rbind(
    row("Production lot size Q (units)", function(x) x$Q),
    row("Adjusted holding cost h' = h x (1 - demand / P)", function(x) r$h1),
    row("Production runs per year", function(x) x$runs),
    row("Cycle time T (working days)", function(x) x$T * p$wd),
    row("Uptime T1 (working days)", function(x) x$T1 * p$wd),
    row("Downtime T2 (working days)", function(x) x$T2 * p$wd),
    row("Uptime as % of the cycle", function(x) 100 * x$T1 / x$T),
    row("Maximum inventory H (units)", function(x) x$H),
    row("Annual setup cost", function(x) x$setup_cost),
    row("Annual holding cost", function(x) x$hold_cost),
    row("Annual setup + holding cost", function(x) x$total)
  )
  if (!is.na(p$c) && p$c > 0) {
    out <- rbind(out, row("Annual production cost", function(x) p$lambda * p$c),
                 row("Total annual cost including production", function(x) x$total + p$lambda * p$c))
  }
  out
}

inv_plot_epq <- function(u, wd, nc = 3) {
  unit <- inv_pick_unit(u$T, wd); f <- inv_unit_factor(unit, wd)
  Tt <- u$T * f; T1 <- u$T1 * f
  k <- 0:(nc - 1)
  plot(NA, xlim = c(0, nc * Tt), ylim = c(0, u$H * 1.25), xlab = paste0("Time (", unit, ")"), ylab = "Units on hand",
       main = "Inventory level over time (rounded policy)", yaxs = "i")
  rect(k * Tt, 0, k * Tt + T1, u$H * 1.25, col = "#ecfdf5", border = NA)
  grid(nx = NA, ny = NULL)
  lines(c(as.vector(rbind(k * Tt, k * Tt + T1)), nc * Tt), c(rep(c(0, u$H), nc), 0), lwd = 2.5, col = "#0f766e")
  abline(h = u$H, lty = 2, col = "#f59e0b")
  legend("topright", bg = "white", box.col = NA, horiz = TRUE, cex = 0.9, lty = c(1, 2, NA), lwd = c(2.5, 1, NA), pch = c(NA, NA, 15),
         pt.cex = 2, col = c("#0f766e", "#f59e0b", "#a7f3d0"),
         legend = c("Inventory", paste("H =", inv_num(u$H, 1)), "Producing (uptime)"))
}

inv_epq_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      inv_item_ui(ns),
      inv_rate_ui(ns, "demand", "Demand (\u03bb)", "Units sold or used in the chosen time unit.", 2500, "year"),
      inv_rate_ui(ns, "P", "Production rate (P)", "Units you can produce in the chosen time unit when the line is running. It must be larger than the demand.", 10000, "year"),
      step_h(2, "Costs"),
      numericInput(ns("K"), lab("Cost of one setup (K)", "Paid for every production run: preparing machines, cleaning, test pieces."), value = 50, min = 0),
      inv_hold_ui(ns, "ic", h = 0.6, I = 30, c = 2),
      run_ui(ns)
    ),
    mainPanel(width = 8, inv_result_ui(ns, guide(
      "We make the item ourselves: how many units per production run?",
      "Like the EOQ, but the units arrive one by one while the line is running, so the stock builds up slowly. EPQ = economic production quantity.",
      list("Choose an item of the list or type the values.", "Enter the production rate, the setup cost and the holding cost.", "Press Run."),
      inv_symbols("lambda", "P", "K", "h", "h1", "Q", "T1", "T2", "H"))))
  )
}

inv_epq_server <- function(id, data, wd) {
  moduleServer(id, function(input, output, session) {
    inv_item_server(input, output, session, data, c(demand = "demand", K = "K", c = "cost", hold = "hold", P = "P"))
    r <- eventReactive(input$run, {
      p <- inv_read_common(input, wd(), need_lead = FALSE, K_label = "Setup cost K")
      inv_stop_if(c(p$msgs, inv_check(input$P, "Production rate P")))
      p$P <- input$P * inv_per_year(input$P_unit, wd())
      if (p$P <= p$lambda * (1 + 1e-9)) {
        inv_stop_if(sprintf("The production rate P (%s per year) must be larger than the demand (%s per year); otherwise the plant cannot meet the demand.",
                            inv_num(p$P), inv_num(p$lambda)))
      }
      c(inv_epq(p$lambda, p$P, p$K, p$h), list(p = p))
    })
    run_server(input, output, r, extra = wd)
    sentence <- reactive({
      u <- r()$used; w <- r()$p$wd
      sprintf("Produce %s per run and start a new run when the stock reaches zero; this happens about every %s, and each run takes about %s.",
              inv_units(u$Q), inv_duration(u$T, w), inv_duration(u$T1, w))
    })
    cards <- reactive({
      u <- r()$used
      c("Units per run (Q)" = inv_units(u$Q), "Highest stock (H)" = inv_units(ceiling(u$H)), "Time between runs" = inv_duration(u$T, r()$p$wd),
        "Setup + holding cost per year" = inv_num(u$total))
    })
    inv_result_server(output, sentence, cards, reactive(inv_epq_table(r(), r()$p)), "epq_policy")
    output$plot <- renderPlot(inv_plot_epq(r()$used, r()$p$wd))
  })
}


# ############################################################
# 5. ALL-UNITS QUANTITY DISCOUNT
# ############################################################

inv_sample_breaks <- data.frame(from = c(0, 300, 600, 1000, 5000), price = c(10, 9.75, 9.5, 9.4, 9))

inv_check_breaks <- function(b) {
  m <- character(0)
  if (anyNA(b$from))  m <- c(m, "A 'From quantity' value is missing in the price table.")
  if (anyNA(b$price)) m <- c(m, "A unit price is missing in the price table.")
  if (any(b$from < 0, na.rm = TRUE))   m <- c(m, "Quantities in the price table cannot be negative.")
  if (any(b$price <= 0, na.rm = TRUE)) m <- c(m, "Unit prices must be greater than zero.")
  if (length(m)) return(m)
  if (any(b$from != floor(b$from))) m <- c(m, "Price breaks must be whole quantities.")
  if (b$from[1] > 1) m <- c(m, "The first price range must start at 0 (or 1).")
  if (any(diff(b$from) <= 0)) m <- c(m, "The price breaks are not in increasing order: every 'From quantity' must be larger than the one above it.")
  if (any(diff(b$price) > 0)) m <- c(m, "The unit price must not increase when the order quantity increases.")
  m
}

# For every price: EOQ, is it realizable (inside its own range), candidate quantity, annual cost.
#   EOQ above the range : skip, the next (lower) price is cheaper
#   EOQ inside the range: the EOQ (rounded up) is the candidate
#   EOQ below the range : the breakpoint is the candidate
# h_i = I x price when an interest rate is given, otherwise the same h for every price.
inv_discount <- function(lambda, K, b, h = NA, I = NA) {
  n <- nrow(b)
  lo <- b$from; up <- c(b$from[-1], Inf)
  hi <- if (is.na(I)) rep(h, n) else I * b$price
  eoq <- sqrt(2 * K * lambda / hi)
  cand <- rep(NA_real_, n); why <- character(n)
  for (i in seq_len(n)) {
    if (eoq[i] >= up[i]) {
      why[i] <- "No (above range)"
    } else if (eoq[i] >= lo[i]) {
      why[i] <- "Yes"
      cand[i] <- inv_ceil(eoq[i])
      if (cand[i] >= up[i]) cand[i] <- ceiling(up[i]) - 1               # stay inside the range
      if (cand[i] < lo[i] || cand[i] < 1) cand[i] <- NA_real_           # no whole number in the range
    } else {
      why[i] <- "No (below range)"
      cand[i] <- inv_ceil(lo[i])
      if (cand[i] >= up[i]) cand[i] <- NA_real_
    }
  }
  tab <- data.frame(`Unit price` = b$price, From = lo, Below = up, EOQ = eoq, `Realizable?` = why,
                    `Candidate Q` = cand, `Ordering cost` = K * lambda / cand, `Holding cost` = hi * cand / 2,
                    `Purchase cost` = lambda * b$price, check.names = FALSE, stringsAsFactors = FALSE)
  tab[["Total annual cost"]] <- tab[["Ordering cost"]] + tab[["Holding cost"]] + tab[["Purchase cost"]]
  tab[["Purchase cost"]][is.na(cand)] <- NA
  best <- which.min(tab[["Total annual cost"]])
  tab$Best <- ifelse(seq_len(n) == best, "best", "")
  list(tab = tab, best = best, h = hi, Q = cand[best], price = b$price[best], total = tab[["Total annual cost"]][best])
}

inv_plot_discount <- function(r, lambda, K) {
  tab <- r$tab; n <- nrow(tab)
  cols <- grDevices::hcl.colors(max(n, 2), "Dark 3")[seq_len(n)]
  tc <- function(i, Q) K * lambda / Q + r$h[i] * Q / 2 + lambda * tab[["Unit price"]][i]
  cand <- tab[["Candidate Q"]]
  xmax <- max(c(tab$From, cand, tab$EOQ), na.rm = TRUE) * 1.25
  xmin <- min(c(tab$EOQ, cand), na.rm = TRUE) * 0.25
  use_log <- xmax / xmin > 30                                         # wide ranges: logarithmic axis
  x <- if (use_log) exp(seq(log(xmin), log(xmax), length.out = 500)) else seq(xmin, xmax, length.out = 500)
  lowest <- vapply(seq_len(n), function(i) tc(i, tab$EOQ[i]), numeric(1))
  yr <- range(c(lowest, tab[["Total annual cost"]]), na.rm = TRUE)
  pad <- max(diff(yr), yr[2] * 0.004)
  plot(NA, xlim = range(x), ylim = c(yr[1] - 0.15 * pad, yr[2] + 1.1 * pad), log = if (use_log) "x" else "",
       xlab = paste0("Order quantity Q", if (use_log) " (log scale)" else ""), ylab = "Total annual cost", main = "Cost curves of all prices")
  grid()
  for (q in tab$From[-1]) abline(v = q, lty = 3, col = "grey60")
  for (i in seq_len(n)) {
    lines(x, tc(i, x), col = cols[i], lty = 2, lwd = 1)
    v <- sort(c(x[x >= tab$From[i] & x < tab$Below[i]], max(tab$From[i], min(x)),
                min(tab$Below[i], max(x))))
    lines(v, tc(i, v), col = cols[i], lwd = 4)
  }
  ok <- which(!is.na(cand))
  points(cand[ok], tab[["Total annual cost"]][ok], pch = 21, bg = "white", col = cols[ok], cex = 1.5, lwd = 2)
  points(r$Q, r$total, pch = 23, bg = "#f59e0b", col = "#78350f", cex = 2.2)
  legend("top", bg = "white", box.col = "#e2e8f0", cex = 0.85, ncol = 4,
         lty = c(rep(1, n), 2, NA, NA), lwd = c(rep(4, n), 1, NA, NA), pch = c(rep(NA, n + 1), 21, 23),
         col = c(cols, "grey40", "grey40", "#78350f"), pt.bg = c(rep(NA, n + 1), "white", "#f59e0b"),
         legend = c(paste("Price", inv_num(tab[["Unit price"]])), "Price not valid here", "Candidate", paste("Best: Q =", inv_num(r$Q))))
}

inv_discount_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      inv_item_ui(ns),
      inv_rate_ui(ns, "demand", "Demand (\u03bb)", "Units sold or used in the chosen time unit.", 6240, "year"),
      step_h(2, "Costs"),
      numericInput(ns("K"), lab("Cost of one order (K)", "Paid for every order, whatever its size: paperwork, transport, receiving."), value = 12, min = 0),
      inv_hold_ui(ns, "ic", h = 1.33, I = 14),
      conditionalPanel("input.h_mode == 'ic'", ns = ns, helpText("The holding cost is calculated separately for every price of the table below.")),
      step_h(3, "Price list of the supplier"),
      inv_grid_ui(ns("breaks")),
      helpText("Each price applies to ALL units of an order of at least this size."),
      step_h(4, "Delivery"),
      inv_lead_ui(ns, 1, "week"),
      run_ui(ns)
    ),
    mainPanel(
      width = 8,
      inv_result_ui(ns, guide("The supplier is cheaper for large orders: is it worth ordering more?",
                              "Compares the lower price with the cost of the extra stock, for every price of the list. The discount applies to all units of the order.",
                              list("Choose an item of the list or type the values.", "Copy the price list of the supplier.", "Press Run."),
                              c(inv_symbols("lambda", "K", "h", "Q", "R"),
                                list(c("EOQ", "Economic order quantity", "the best quantity for one price, if there were no limits"),
                                     c("Yes?", "Realizable", "the EOQ lies inside the range in which its price is valid"),
                                     c("Q?", "Candidate Q", "the best allowed quantity for one price: its EOQ, or the smallest quantity that gets this price. Empty if the EOQ is above the range, because the next lower price is then cheaper")))),
                    plot_height = "420px", table_title = "Comparison of the prices",
                    extra = tagList(h4(class = "inv-h", "Best policy"), div(class = "inv-tbl", tableOutput(ns("best")))))
    )
  )
}

inv_discount_server <- function(id, data, wd) {
  moduleServer(id, function(input, output, session) {
    inv_item_server(input, output, session, data, c(demand = "demand", K = "K", hold = "hold", lead = "lead"))
    breaks <- inv_grid_server("breaks", inv_sample_breaks,
                              list(from = lab("From quantity", "Smallest order that gets this price. The first row starts at 0."), price = lab("Unit price", "Price of one unit for an order of at least this size.")),
                              next_row = function(df) data.frame(from = NA_real_, price = NA_real_))
    r <- eventReactive(input$run, {
      p <- inv_read_common(input, wd(), need_c = FALSE)
      inv_stop_if(c(p$msgs, inv_check_breaks(breaks())))
      res <- inv_discount(p$lambda, p$K, breaks(), h = p$h, I = p$I)
      u <- inv_policy(res$Q, p$lambda, p$K, res$h[res$best], p$tau)
      u$R <- inv_ceil(u$R)
      list(res = res, used = u, p = p)
    })
    run_server(input, output, r, extra = wd)
    res <- reactive(r()$res)
    used <- reactive(r()$used)
    sentence <- reactive({
      paste(inv_order_sentence(used(), r()$p$wd),
            sprintf("The unit price is %s and the total annual cost is %s.", inv_num(res()$price), inv_num(res()$total)))
    })
    cards <- reactive(c("Order quantity (Q)" = inv_units(used()$Q), "Unit price" = inv_num(res()$price), "Reorder point (R)" = inv_units(used()$R),
                        "Total annual cost, with purchases" = inv_num(res()$total)))
    inv_result_server(output, sentence, cards, reactive(res()$tab), "quantity_discount_policy")
    output$best <- renderTable({
      u <- used()
      inv_display(data.frame(`Order quantity Q` = u$Q, `Unit price` = res()$price, `Orders per year` = u$orders,
                             `Weeks between orders` = u$T * 52, `Reorder point R` = u$R, `Orders on the way` = u$onway,
                             `Total annual cost` = res()$total, check.names = FALSE))
    })
    output$plot <- renderPlot(inv_plot_discount(res(), r()$p$lambda, r()$p$K))
  })
}


# ############################################################
# 6. SINGLE PERIOD (NEWSVENDOR)
# ############################################################

# Sample table: Billy's Bakery (lecture notes, practice 1)
inv_sample_discrete <- data.frame(demand = seq(0, 35, 5), prob = c(0.05, 0.10, 0.15, 0.20, 0.20, 0.15, 0.10, 0.05))

# Demand table of a file: a demand column and a probability (or frequency) column
inv_parse_discrete <- function(tab) {
  df <- tab$df
  if (ncol(df) < 2) stop("The file needs a demand column and a probability column.")
  i <- grep("prob|freq|p\\(|^p$|^f$|weeks|count", names(df), ignore.case = TRUE)[1]
  if (is.na(i)) i <- 2
  j <- setdiff(grep("demand|quantity|units|^d$|^q$|^x$", names(df), ignore.case = TRUE), i)[1]
  if (is.na(j)) j <- setdiff(seq_along(df), i)[1]
  out <- data.frame(demand = inv_to_num(df[[j]], tab$dec), prob = inv_to_num(df[[i]], tab$dec))
  out <- out[!(is.na(out$demand) & is.na(out$prob)), , drop = FALSE]
  if (nrow(out) == 0) stop("No numbers were found in the demand and probability columns.")
  out
}

inv_check_discrete <- function(d) {
  m <- character(0)
  if (anyNA(d$demand)) m <- c(m, "A demand value is missing in the demand table.")
  if (anyNA(d$prob))   m <- c(m, "A probability is missing in the demand table.")
  if (any(d$demand < 0, na.rm = TRUE)) m <- c(m, "Demand values cannot be negative.")
  if (any(d$prob < 0, na.rm = TRUE))   m <- c(m, "Probabilities cannot be negative.")
  if (length(m)) return(m)
  s <- sum(d$prob)
  counts <- s > 1 && all(abs(d$prob - round(d$prob)) < 1e-9)          # whole numbers = frequencies
  if (!counts && abs(s - 1) > 0.005) {
    m <- sprintf("The probabilities add up to %s; they must add up to 1 (or enter whole-number frequencies).", inv_num(s, 4))
  }
  m
}

# Sorts the table, adds up repeated values and scales the probabilities to exactly 1
inv_clean_discrete <- function(d) {
  a <- tapply(d$prob, d$demand, sum)
  x <- as.numeric(names(a)); o <- order(x)
  data.frame(demand = x[o], prob = as.numeric(a)[o] / sum(a))
}

# dist: list(type = "normal", mu, sigma) or list(type = "discrete", tab)
inv_nv_cdf <- function(Q, dist) {
  if (dist$type == "normal") pnorm(Q, dist$mu, dist$sigma) else sum(dist$tab$prob[dist$tab$demand <= Q + 1e-9])
}
inv_nv_mean <- function(dist) if (dist$type == "normal") dist$mu else sum(dist$tab$demand * dist$tab$prob)
inv_nv_short <- function(Q, dist) {                                    # expected units short, n(Q)
  if (dist$type == "normal") {
    z <- (Q - dist$mu) / dist$sigma
    dist$sigma * (dnorm(z) - z * (1 - pnorm(z)))
  } else sum(pmax(dist$tab$demand - Q, 0) * dist$tab$prob)
}

inv_newsvendor <- function(cost, price, salvage, penalty, dist, u = 0) {
  co <- cost - salvage
  cu <- price - cost + penalty
  cr <- cu / (cu + co)
  if (dist$type == "normal") {
    Q <- max(0, qnorm(cr, dist$mu, dist$sigma))
  } else {
    Fq <- cumsum(dist$tab$prob)
    Q <- dist$tab$demand[which(Fq >= cr - 1e-9)[1]]
  }
  f <- function(Q) {
    short <- inv_nv_short(Q, dist)
    over <- Q - inv_nv_mean(dist) + short
    G <- co * over + cu * short
    list(Q = Q, met = inv_nv_cdf(Q, dist), over = over, short = short, G = G,
         profit = (price - cost) * inv_nv_mean(dist) - G)
  }
  Qr <- inv_ceil(Q)
  order <- max(0, inv_ceil(Qr - u))
  list(co = co, cu = cu, cr = cr, target = Q, target_rounded = Qr,
       exact = f(max(Q, u)), used = f(u + order), order = order, u = u)
}

inv_nv_table <- function(r, dist) {
  row <- function(label, a, b = a) data.frame(Measure = label, `Exact optimum` = a, `Rounded policy (used)` = b, check.names = FALSE)
  e <- r$exact; u <- r$used
  rbind(
    row("Overage cost (one unit too many) = c - v", r$co),
    row("Underage cost (one unit too few) = r - c + g", r$cu),
    row("Critical ratio = underage / (underage + overage)", round(r$cr, 4)),
    if (dist$type == "normal") row("z value of the critical ratio", qnorm(r$cr)),
    row("Optimal stock level Q* (units)", r$target, r$target_rounded),
    row("Starting inventory u (units)", r$u),
    row("Units to order now", max(0, e$Q - r$u), r$order),
    row("Stock after ordering (units)", e$Q, u$Q),
    row("Probability that all demand is met (%)", 100 * e$met, 100 * u$met),
    row("Expected units left over", e$over, u$over),
    row("Expected units short", e$short, u$short),
    row("Expected overage + underage cost", e$G, u$G),
    row(if (r$u > 0) "Expected profit (starting stock valued at unit cost)" else "Expected profit", e$profit, u$profit)
  )
}

inv_plot_newsvendor <- function(r, dist) {
  op <- par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1)); on.exit(par(op))
  Q <- r$used$Q
  if (dist$type == "normal") {
    x <- seq(max(0, dist$mu - 3.5 * dist$sigma), max(dist$mu + 3.5 * dist$sigma, Q), length.out = 300)
    plot(x, pnorm(x, dist$mu, dist$sigma), type = "l", lwd = 2.5, col = "#0f766e", ylim = c(0, 1),
         xlab = "Demand", ylab = "F(Q)", main = "Cumulative demand distribution")
  } else {
    d <- dist$tab
    pad <- max(diff(range(d$demand)) * 0.08, 1)
    x <- seq(max(0, min(d$demand, Q) - pad), max(c(d$demand, Q)) + pad, length.out = 300)
    plot(stepfun(d$demand, c(0, cumsum(d$prob))), xlim = range(x), ylim = c(0, 1), lwd = 2.5, col = "#0f766e", pch = 19,
         xlab = "Demand", ylab = "F(Q)", main = "Cumulative demand distribution")
  }
  abline(h = r$cr, lty = 2, col = "#f59e0b", lwd = 1.5); abline(v = Q, lty = 2, col = "#1e293b")
  Qs <- r$target_rounded
  if (Q > Qs) {                                                   # starting inventory above the target: show both levels
    abline(v = Qs, lty = 3, col = "#475569")
    text(Qs, 0.14, paste0("Q* = ", inv_num(Qs), " "), adj = 1, cex = 0.95, font = 2, col = "#475569")
  }
  text(min(x), r$cr, paste("critical ratio =", inv_num(r$cr, 3)), adj = c(0, -0.5), cex = 0.85, col = "#b45309")
  text(Q, 0.04, paste0(if (Q > Qs) " Stock = " else " Q* = ", inv_num(Q)), adj = if (Q > mean(range(x))) 1.05 else 0, cex = 0.95, font = 2)
  G <- vapply(x, function(q) {
    s <- inv_nv_short(q, dist)
    r$co * (q - inv_nv_mean(dist) + s) + r$cu * s
  }, numeric(1))
  plot(x, G, type = "l", lwd = 2.5, col = "#0f766e", xlab = "Stock level Q", ylab = "Expected cost G(Q)",
       main = "Expected overage + underage cost")
  points(Q, r$used$G, pch = 23, bg = "#f59e0b", col = "#78350f", cex = 2)
}

inv_newsvendor_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      inv_item_ui(ns),
      step_h(2, "Prices and costs"),
      numericInput(ns("c"), lab("Unit cost (c)", "What you pay for one unit."), value = 0.25, min = 0),
      numericInput(ns("price"), lab("Selling price (r)", "What a customer pays for one unit."), value = 0.75, min = 0),
      numericInput(ns("salvage"), lab("Salvage value (v)", "What you still get for a unit that is left over at the end. 0 if you throw it away."), value = 0.10, min = 0),
      numericInput(ns("penalty"), lab("Penalty for a lost customer (g), optional", "Extra loss when a customer finds no stock, for example lost goodwill. Leave 0 if you do not know."), value = 0, min = 0),
      numericInput(ns("u"), lab("Units already in stock (u), optional", "They are subtracted from the order."), value = 0, min = 0),
      step_h(3, "Demand in the selling period"),
      radioButtons(ns("dist"), lab("What do you know about the demand?", "Average and spread: demand is assumed to follow a normal distribution. Table: you list the possible demands and how likely they are."),
                   choices = c("Average and spread (normal distribution)" = "normal", "A table of possible demands" = "discrete")),
      conditionalPanel("input.dist == 'normal'", ns = ns,
                       numericInput(ns("mu"), lab("Average demand (\u03bc)", "The mean demand of one selling period."), value = 11.73, min = 0),
                       numericInput(ns("sigma"), lab("Standard deviation (\u03c3)", "How much the demand varies. In about 2 of 3 periods it is within one standard deviation of the average."), value = 4.74, min = 0)),
      conditionalPanel("input.dist == 'discrete'", ns = ns,
                       fileInput(ns("file"), "Upload the table (.csv / .xlsx) or edit it below", accept = c(".csv", ".xlsx", ".xls")),
                       uiOutput(ns("file_error")),
                       inv_grid_ui(ns("table_in")),
                       helpText("Enter probabilities that add up to 1, or whole-number frequencies (e.g. number of weeks).")),
      run_ui(ns)
    ),
    mainPanel(
      width = 8,
      inv_result_ui(ns, guide("We can order only once before the season: how many units?",
                              "For newspapers, fresh food, fashion or event tickets. Too many units are left over, too few mean lost sales. The best quantity balances both risks.",
                              list("Enter the prices and costs.", "Describe the demand of the selling period.", "Press Run."),
                              inv_symbols("c", "r", "v", "g", "co", "cu", "CR", "Q", "u")),
                    extra = conditionalPanel(sprintf("output['%s']", ns("is_table")),
                                             h4(class = "inv-h", "Cumulative distribution"),
                                             div(class = "inv-tbl", tableOutput(ns("cdf")))))
    )
  )
}

inv_newsvendor_server <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    inv_item_server(input, output, session, data, c(c = "cost", price = "price", salvage = "salvage"))
    upload <- reactive({
      req(input$file)
      tryCatch(list(df = inv_parse_discrete(inv_read_table(input$file$datapath, input$file$name))),
               error = function(e) list(error = conditionMessage(e)))
    })
    output$file_error <- renderUI(inv_warn_box(upload()$error))
    grid <- inv_grid_server("table_in", inv_sample_discrete, list(demand = lab("Demand", "A possible demand in the period."), prob = lab("Probability", "How likely it is (0 to 1), or how often it happened.")),
                            next_row = function(df) data.frame(demand = NA_real_, prob = NA_real_),
                            loaded = reactive(req(upload()$df)))
    opt <- function(x) if (is.null(x) || is.na(x)) 0 else x              # empty optional field = 0
    msgs <- reactive({
      m <- c(inv_check(input$c, "Unit cost c"), inv_check(input$price, "Selling price r"),
             inv_check(input$salvage, "Salvage value v", zero_ok = TRUE),
             inv_check(opt(input$penalty), "Penalty cost g", zero_ok = TRUE),
             inv_check(opt(input$u), "Starting inventory u", zero_ok = TRUE))
      if (length(m) == 0) {
        if (input$salvage >= input$c) m <- c(m, "The salvage value must be lower than the unit cost; otherwise an unsold unit costs nothing and the order quantity has no limit.")
        if (input$price - input$c + opt(input$penalty) <= 0) m <- c(m, "The selling price (plus the penalty cost) must be higher than the unit cost; otherwise it is best to order nothing.")
      }
      c(m, if (input$dist == "normal") c(inv_check(input$mu, "Mean demand"), inv_check(input$sigma, "Standard deviation"))
        else inv_check_discrete(grid()))
    })
    r <- eventReactive(input$run, {
      inv_stop_if(msgs())
      dist <- if (input$dist == "normal") list(type = "normal", mu = input$mu, sigma = input$sigma)
              else list(type = "discrete", tab = inv_clean_discrete(grid()))
      list(res = inv_newsvendor(input$c, input$price, input$salvage, opt(input$penalty), dist, opt(input$u)), dist = dist)
    })
    run_server(input, output, r)
    res <- reactive(r()$res)
    dist <- reactive(r()$dist)
    output$is_table <- reactive(dist()$type == "discrete")
    outputOptions(output, "is_table", suspendWhenHidden = FALSE)
    sentence <- reactive({
      r <- res()
      start <- if (r$u == 0) sprintf("Order %s for the period", inv_units(r$order))
      else if (r$order > 0) sprintf("Order %s to raise the stock from %s to %s", inv_units(r$order), inv_num(r$u), inv_units(r$used$Q))
      else sprintf("Do not order: the starting inventory (%s) already covers the target of %s", inv_num(r$u), inv_units(r$target_rounded))
      level <- r$used$Q
      sprintf("%s; all demand is then met with a probability of %s%%.", start, inv_num(100 * inv_nv_cdf(level, dist()), 1))
    })
    cards <- reactive(c("Order now" = inv_units(res()$order), "Best stock level (Q*)" = inv_units(res()$target_rounded),
                        "Critical ratio" = paste0(inv_num(100 * res()$cr, 1), "%"), "Expected profit" = inv_num(res()$used$profit)))
    inv_result_server(output, sentence, cards, reactive(inv_nv_table(res(), dist())), "newsvendor_policy")
    output$cdf <- renderTable({
      req(dist()$type == "discrete")
      d <- dist()$tab
      data.frame(Demand = inv_num(d$demand), `Probability` = inv_num(d$prob, 4), `F(Q)` = inv_num(cumsum(d$prob), 4),
                 ` ` = ifelse(d$demand == res()$target, "<-- first F(Q) >= critical ratio", ""), check.names = FALSE)
    })
    output$plot <- renderPlot(inv_plot_newsvendor(res(), dist()))
  })
}


# ############################################################
# 7. MAIN MENU (app.R calls these two functions)
# ############################################################

inventory_planning_ui <- function(id) {
  ns <- NS(id)
  tagList(
    inv_css,
    inv_banner("Inventory Planning",
               "How much should we order, when should we order, and what does it cost?"),
    div(class = "inv-data", fluidRow(
      column(4, radioButtons(ns("source"), lab("Item list (used by all tabs)", "ABC analysis uses the whole list. In the other tabs you can fill in the fields from one item, or type your own values."),
                             choices = c("Use the sample data" = "sample", "Upload my own file (.csv / .xlsx)" = "upload")),
             downloadLink(ns("sample_csv"), "Download the sample file to see the format")),
      column(5, conditionalPanel("input.source == 'upload'", ns = ns,
                                 fileInput(ns("file"), "Item file", accept = c(".csv", ".xlsx", ".xls")),
                                 helpText("Required columns: Item code, Annual demand, Unit cost. Optional: Order cost, Holding cost",
                                          "or Interest rate (%), Lead time (days), Production rate, Selling price, Salvage value. An interest rate of 25% can be written as 25, 25% or 0.25.")),
             uiOutput(ns("status"))),
      column(3, numericInput(ns("wd"), lab("Working days per year", "Used to convert values per day into values per year."), value = 250, min = 1, max = 366, step = 1),
             helpText("1 year = 52 weeks = 12 months"))
    )),
    tabsetPanel(
      tabPanel("ABC analysis", br(), inv_abc_ui(ns("abc"))),
      tabPanel("EOQ and reorder point", br(), inv_eoq_ui(ns("eoq"))),
      tabPanel("Production lot size (EPQ)", br(), inv_epq_ui(ns("epq"))),
      tabPanel("All-units quantity discount", br(), inv_discount_ui(ns("discount"))),
      tabPanel("Single period (Newsvendor)", br(), inv_newsvendor_ui(ns("newsvendor")))
    )
  )
}

inventory_planning_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    # list(items, has, lead_unit, P_unit) or list(error)
    data <- reactive({
      if (input$source == "sample") return(inv_parse_items(list(df = inv_sample_items, dec = ".")))
      if (is.null(input$file)) return(list(error = "Upload an item file, or switch to the sample data."))
      tryCatch(inv_parse_items(inv_read_table(input$file$datapath, input$file$name)),
               error = function(e) list(error = conditionMessage(e)))
    })
    wd <- reactive(input$wd)

    output$status <- renderUI({
      d <- data()
      if (!is.null(d$error)) return(if (is.null(input$file)) NULL else inv_warn_box(d$error))
      div(class = "inv-note", sprintf("%d items loaded.", nrow(d$items)))
    })
    output$sample_csv <- inv_download("sample_items", reactive(inv_sample_items))

    inv_abc_server("abc", data)
    inv_eoq_server("eoq", data, wd)
    inv_epq_server("epq", data, wd)
    inv_discount_server("discount", data, wd)
    inv_newsvendor_server("newsvendor", data)
  })
}
