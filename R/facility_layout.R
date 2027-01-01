# ============================================================
# FACILITY LAYOUT (Assignment 4)
# File location: R/facility_layout.R
# Functions used by app.R: facility_layout_ui and facility_layout_server
#
# CONTENTS
#   1. Shared helpers      CSS, banner, number formatting, matrix inputs
#   2. From-to chart       Trips x Distance x Unit cost, row/col totals, largest cells
#   3. Assignment model    Hungarian method with M (not allowed) and dummy machines
#   4. Pairwise exchange   CRAFT-style centroid swap with rectilinear distance
#   5. Main menu           facility_layout_ui and facility_layout_server
# ============================================================
library(shiny)


# ############################################################
# 1. SHARED HELPERS
# ############################################################

fl_css <- tags$style(HTML("
  .fl-banner{background:linear-gradient(120deg,#0f766e,#14b8a6);color:#fff;padding:18px 24px;
             border-radius:12px;margin:14px 0 16px 0;}
  .fl-banner h2{margin:0 0 4px 0;font-size:24px;font-weight:700;}
  .fl-banner p{margin:0;opacity:.92;}
  .fl-note{background:#ecfdf5;border-left:4px solid #14b8a6;padding:8px 12px;margin:8px 0 14px 0;
           border-radius:4px;color:#134e4a;}
  .fl-warn{background:#fffbeb;border-left:4px solid #f59e0b;padding:8px 12px;margin:8px 0 14px 0;
           border-radius:4px;color:#78350f;}
  .fl-h{margin-top:20px;color:#134e4a;font-weight:600;}
  .fl-grid-wrap{overflow-x:auto;margin-bottom:12px;}
  table.fl-mat-in{border-collapse:collapse;font-size:13px;}
  table.fl-mat-in th{background:#f0fdfa;color:#134e4a;padding:5px 7px;text-align:center;
                     border:1px solid #cbd5e1;font-weight:600;white-space:nowrap;}
  table.fl-mat-in td{padding:3px;border:1px solid #e2e8f0;text-align:center;}
  table.fl-mat-in input{width:64px !important;padding:3px 5px !important;height:28px !important;
                        font-size:12px !important;text-align:right;margin:0 auto;}
  table.fl-mat-in .form-group{margin-bottom:0 !important;}
  table.fl-out{border-collapse:collapse;width:auto;min-width:45%;font-size:13px;margin-bottom:14px;}
  table.fl-out th{background:#f0fdfa;color:#134e4a;padding:6px 10px;border:1px solid #cbd5e1;
                  text-align:right;font-weight:600;white-space:nowrap;}
  table.fl-out th:first-child{text-align:left;}
  table.fl-out td{padding:6px 10px;border:1px solid #e2e8f0;text-align:right;white-space:nowrap;}
  table.fl-out td:first-child{text-align:left;font-weight:600;background:#f8fafc;}
  table.fl-out tr.fl-tot-row td{font-weight:700;background:#f0fdfa;border-top:2px solid #0f766e;}
  table.fl-out td.fl-tot-col{font-weight:700;background:#f0fdfa;border-left:2px solid #0f766e;}
  table.fl-out td.fl-hi-max{background:#fef3c7 !important;color:#92400e;font-weight:700;
                            border:2px solid #f59e0b !important;}
  table.fl-out td.fl-hi-assign{background:#ccfbf1 !important;color:#0f766e;font-weight:700;
                               border:2px solid #0f766e !important;}
  table.fl-out td.fl-forbid{background:#fef2f2;color:#b91c1c;font-weight:600;}
  table.fl-out tr.fl-best-row td{background:#ccfbf1 !important;font-weight:700;color:#134e4a;}
  table.fl-out tr.fl-dummy-row td{color:#64748b;font-style:italic;}
"))

fl_banner <- function(title, subtitle) {
  div(class = "fl-banner", h2(title), p(subtitle))
}

fl_num <- function(x, digits = 2) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (is.infinite(v)) return("M")
    s <- formatC(round(v, digits) + 0, format = "f", digits = digits, big.mark = ",")
    if (grepl("\\.", s)) sub("\\.?0+$", "", s) else s
  }, character(1))
}

fl_parse_names <- function(txt, n, prefix) {
  parts <- if (is.null(txt) || !nzchar(trimws(txt))) character(0)
           else trimws(strsplit(txt, ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  out <- if (prefix == "Dept") LETTERS[seq_len(n)] else paste0(prefix, seq_len(n))
  k <- min(length(parts), n)
  if (k > 0) out[1:k] <- parts[1:k]
  make.unique(out)
}

fl_matrix_grid_ui <- function(ns, prefix, row_names, col_names, defaults, input,
                              zero_diag = FALSE, text_mode = FALSE) {
  hdr <- tags$tr(tags$th(""), lapply(col_names, tags$th))
  rows <- lapply(seq_along(row_names), function(i) {
    cells <- lapply(seq_along(col_names), function(j) {
      id_raw <- paste0(prefix, "_", i, "_", j)
      cur <- isolate(input[[id_raw]])
      def_val <- if (i <= nrow(defaults) && j <= ncol(defaults)) defaults[i, j] else 0
      val <- if (!is.null(cur)) cur else def_val
      if (zero_diag && i == j) {
        tags$td(style = "background:#f1f5f9;color:#94a3b8;font-weight:600;", "0")
      } else if (text_mode) {
        tags$td(textInput(ns(id_raw), NULL, value = as.character(val), width = "64px"))
      } else {
        tags$td(numericInput(ns(id_raw), NULL, value = as.numeric(val), min = 0, width = "64px"))
      }
    })
    tags$tr(tags$th(row_names[i]), cells)
  })
  div(class = "fl-grid-wrap", tags$table(class = "fl-mat-in", tags$thead(hdr), tags$tbody(rows)))
}

fl_read_num_matrix <- function(input, prefix, nr, nc, defaults, zero_diag = FALSE) {
  m <- matrix(0, nrow = nr, ncol = nc)
  for (i in seq_len(nr)) {
    for (j in seq_len(nc)) {
      if (zero_diag && i == j) {
        m[i, j] <- 0
      } else {
        v <- input[[paste0(prefix, "_", i, "_", j)]]
        m[i, j] <- if (is.null(v)) {
          if (i <= nrow(defaults) && j <= ncol(defaults)) as.numeric(defaults[i, j]) else 0
        } else as.numeric(v)
      }
    }
  }
  m
}


# ############################################################
# 2. FROM-TO CHART
# ############################################################

fl_ft_sample_trips <- matrix(c(
  0,  40, 15,  5, 10,
  20,  0, 55, 25,  0,
  10, 30,  0, 60, 15,
   0, 15, 20,  0, 50,
  35,  5, 10, 25,  0
), nrow = 5, byrow = TRUE)

fl_ft_sample_dist <- matrix(c(
   0, 10, 20, 30, 25,
  10,  0, 10, 20, 15,
  20, 10,  0, 10, 20,
  30, 20, 10,  0, 10,
  25, 15, 20, 10,  0
), nrow = 5, byrow = TRUE)

fl_from_to_calc <- function(trips, dist, unit_cost = 1, top_k = 3) {
  cost <- trips * dist * unit_cost
  row_tot <- rowSums(cost)
  col_tot <- colSums(cost)
  grand_tot <- sum(cost)

  pos_vals <- sort(as.vector(cost)[as.vector(cost) > 0], decreasing = TRUE)
  if (length(pos_vals) == 0 || top_k <= 0) {
    hi <- matrix(FALSE, nrow = nrow(cost), ncol = ncol(cost))
  } else {
    cutoff <- pos_vals[min(top_k, length(pos_vals))]
    hi <- (cost >= cutoff - 1e-9) & (cost > 0)
  }

  list(cost = cost, row_tot = row_tot, col_tot = col_tot,
       grand_tot = grand_tot, total_trips = sum(trips), highlight = hi)
}

fl_from_to_table_ui <- function(res, names) {
  n <- length(names)
  hdr <- tags$tr(tags$th("From \\ To"), lapply(names, tags$th), tags$th("Row total"))
  body_rows <- lapply(seq_len(n), function(i) {
    cells <- lapply(seq_len(n), function(j) {
      tags$td(class = if (res$highlight[i, j]) "fl-hi-max" else NULL, fl_num(res$cost[i, j]))
    })
    tags$tr(tags$td(names[i]), cells, tags$td(class = "fl-tot-col", fl_num(res$row_tot[i])))
  })
  tot_row <- tags$tr(
    class = "fl-tot-row",
    tags$td("Column total"),
    lapply(seq_len(n), function(j) tags$td(fl_num(res$col_tot[j]))),
    tags$td(class = "fl-tot-col", fl_num(res$grand_tot))
  )
  div(class = "fl-grid-wrap",
      tags$table(class = "fl-out", tags$thead(hdr), tags$tbody(body_rows, tot_row)))
}

fl_from_to_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      step_h(1, "Departments"),
      numericInput(ns("n"), "Number of departments", value = 5, min = 2, max = 8, step = 1),
      textInput(ns("names"), lab("Department names", "Separate the names with commas, for example Cutting, Welding, Painting."), value = "A, B, C, D, E"),
      step_h(2, "Cost"),
      numericInput(ns("unit_cost"), lab("Cost of one trip per unit of distance", "For example 2 $ per metre: fuel, driver and equipment."), value = 2, min = 0, step = 0.5),
      numericInput(ns("top_k"), lab("How many cells to highlight", "The most expensive connections are marked in amber."), value = 3, min = 1, max = 10, step = 1),
      p("Then fill in the two tables on the right."),
      actionButton(ns("reset"), "Reset sample", class = "btn-default btn-sm"),
      run_ui(ns)
    ),
    mainPanel(
      width = 8,
      fluidRow(
        column(6, h4(class = "fl-h", lab_h("Number of trips", "How often material moves from the department in the row to the department in the column, for example per day.")), uiOutput(ns("trips_grid"))),
        column(6, h4(class = "fl-h", lab_h("Distances", "Distance from the department in the row to the department in the column.")), uiOutput(ns("dist_grid")))
      ),
      result_panel(
        ns, guide("Between which departments do we spend the most on moving material?",
                  "Multiplies trips, distance and cost for every pair of departments. Use it to see which departments should be closer together.",
                  list("Enter the departments and the cost per unit of distance.", "Fill in the trips and the distances in the tables above.", "Press Run."),
                  list(c("Row", "From", "the department where the trip starts"), c("Col", "To", "the department where the trip ends"),
                       c("\u03a3", "Totals", "the sum of a row, a column or the whole table"))),
        uiOutput(ns("summary_note")),
        h4(class = "fl-h", "Handling cost (trips x distance x cost per unit of distance)"),
        uiOutput(ns("cost_table")))
    )
  )
}

fl_from_to_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- reactiveValues(tick = 0L)        # part of the cell ids, so Reset really brings back the sample

    observeEvent(input$reset, {
      updateNumericInput(session, "n", value = 5)
      updateTextInput(session, "names", value = "A, B, C, D, E")
      updateNumericInput(session, "unit_cost", value = 2)
      updateNumericInput(session, "top_k", value = 3)
      rv$tick <- rv$tick + 1L
    })

    n_dept <- reactive(max(2L, min(8L, as.integer(req(input$n)))))
    dept_names <- reactive(fl_parse_names(input$names, n_dept(), "Dept"))

    output$trips_grid <- renderUI({
      rv$tick; nm <- dept_names()
      fl_matrix_grid_ui(ns, paste0("tr", rv$tick), nm, nm, fl_ft_sample_trips, input, zero_diag = TRUE)
    })
    output$dist_grid <- renderUI({
      rv$tick; nm <- dept_names()
      fl_matrix_grid_ui(ns, paste0("ds", rv$tick), nm, nm, fl_ft_sample_dist, input, zero_diag = TRUE)
    })

    res <- eventReactive(input$run, {
      n <- n_dept()
      validate(need(!is.na(input$unit_cost) && input$unit_cost >= 0, "Enter a cost per unit of distance of 0 or more."))
      tr <- fl_read_num_matrix(input, paste0("tr", rv$tick), n, n, fl_ft_sample_trips, zero_diag = TRUE)
      ds <- fl_read_num_matrix(input, paste0("ds", rv$tick), n, n, fl_ft_sample_dist, zero_diag = TRUE)
      validate(need(!anyNA(tr) && all(tr >= 0), "All trips must be non-negative numbers."),
               need(!anyNA(ds) && all(ds >= 0), "All distances must be non-negative numbers."))
      top_k <- if (is.null(input$top_k) || is.na(input$top_k)) 3L else max(1L, as.integer(input$top_k))
      c(fl_from_to_calc(tr, ds, input$unit_cost, top_k), list(names = dept_names()))
    })
    run_server(input, output, res)

    output$summary_note <- renderUI({
      r <- res(); nm <- r$names
      mx <- max(r$cost)
      if (mx <= 0) return(answer("There is no handling cost with these trips and distances."))
      pos <- which(r$cost == mx, arr.ind = TRUE)
      answer(sprintf("The most expensive connection is %s to %s (%s). Try to bring these departments closer together.", nm[pos[1, 1]], nm[pos[1, 2]], fl_num(mx)),
             sprintf("Total handling cost: %s for %s trips. This connection alone is %s%% of it. Amber cells are the most expensive ones.",
                     fl_num(r$grand_tot), fl_num(r$total_trips), fl_num(100 * mx / r$grand_tot, 1)))
    })

    output$cost_table <- renderUI(fl_from_to_table_ui(res(), res()$names))
  })
}


# ############################################################
# 3. ASSIGNMENT MODEL (HUNGARIAN METHOD)
# ############################################################

fl_asgn_sample <- matrix(c(
  "14", "M",  "11", "16", "12",
  "10", "13", "9",  "15", "M",
  "16", "12", "14", "8",  "11",
  "13", "10", "M",  "12", "9"
), nrow = 4, byrow = TRUE)

# Exact O(n^3) Hungarian (Kuhn-Munkres) algorithm for minimization
fl_hungarian_core <- function(A) {
  n <- nrow(A)
  u <- numeric(n + 1); v <- numeric(n + 1)
  p <- integer(n + 1); way <- integer(n + 1)
  for (i in seq_len(n)) {
    p[1] <- i; j0 <- 1L
    minv <- rep(Inf, n + 1); used <- rep(FALSE, n + 1)
    repeat {
      used[j0] <- TRUE; i0 <- p[j0]
      delta <- Inf; j1 <- 1L
      for (j in 2:(n + 1)) {
        if (!used[j]) {
          cur <- A[i0, j - 1L] - u[i0 + 1L] - v[j]
          if (cur < minv[j]) { minv[j] <- cur; way[j] <- j0 }
          if (minv[j] < delta) { delta <- minv[j]; j1 <- j }
        }
      }
      for (j in seq_len(n + 1)) {
        if (used[j]) {
          u[p[j] + 1L] <- u[p[j] + 1L] + delta
          v[j] <- v[j] - delta
        } else {
          minv[j] <- minv[j] - delta
        }
      }
      j0 <- j1
      if (p[j0] == 0L) break
    }
    repeat {
      j1 <- way[j0]; p[j0] <- p[j1]; j0 <- j1
      if (j0 == 1L) break
    }
  }
  ans <- integer(n)
  for (j in 2:(n + 1)) ans[p[j]] <- j - 1L
  ans
}

fl_parse_assign_matrix <- function(raw_mat) {
  nr <- nrow(raw_mat); nc <- ncol(raw_mat)
  cost <- matrix(NA_real_, nrow = nr, ncol = nc)
  for (i in seq_len(nr)) {
    for (j in seq_len(nc)) {
      s <- trimws(as.character(raw_mat[i, j]))
      cost[i, j] <- if (to_lower(s) %in% c("m", "inf", "x", "-")) Inf else suppressWarnings(as.numeric(s))
    }
  }
  cost
}

fl_solve_assignment <- function(cost_mat, mach_names, loc_names) {
  m <- nrow(cost_mat); k <- ncol(cost_mat)
  if (m > k) {
    return(list(ok = FALSE, msg = "More machines than locations. Increase the number of locations."))
  }
  n_dummy <- k - m
  padded <- if (n_dummy > 0) rbind(cost_mat, matrix(0, nrow = n_dummy, ncol = k)) else cost_mat
  row_names <- if (n_dummy > 0) c(mach_names, paste("Dummy", seq_len(n_dummy))) else mach_names
  is_dummy <- c(rep(FALSE, m), rep(TRUE, n_dummy))

  forbid <- is.infinite(padded)
  if (any(rowSums(!forbid) == 0)) {
    return(list(ok = FALSE, msg = "No feasible assignment: at least one machine has all locations marked as M."))
  }

  finite_vals <- padded[!forbid]
  bigM <- if (length(finite_vals) > 0) sum(abs(finite_vals)) * 10 + 1e6 else 1e6
  work <- padded; work[forbid] <- bigM

  assign_col <- fl_hungarian_core(work)
  if (any(forbid[cbind(seq_len(k), assign_col)])) {
    return(list(ok = FALSE, msg = "No feasible assignment exists without using a forbidden (M) pair."))
  }

  chosen_cost <- padded[cbind(seq_len(k), assign_col)]
  pairs <- data.frame(
    Machine = row_names,
    `Assigned location` = loc_names[assign_col],
    Cost = chosen_cost,
    Note = ifelse(is_dummy, "Dummy (location left unassigned)", ""),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  list(ok = TRUE, padded = padded, row_names = row_names, loc_names = loc_names,
       is_dummy = is_dummy, n_dummy = n_dummy, assign_col = assign_col,
       total_cost = sum(chosen_cost), pairs = pairs)
}

fl_assign_matrix_html <- function(mat, row_names, loc_names, assign_col, is_dummy) {
  hdr <- tags$tr(tags$th("Machine \\ Location"), lapply(loc_names, tags$th))
  rows <- lapply(seq_len(nrow(mat)), function(i) {
    cells <- lapply(seq_len(ncol(mat)), function(j) {
      val <- mat[i, j]
      cls <- if (is.infinite(val)) "fl-forbid" else if (assign_col[i] == j) "fl-hi-assign" else NULL
      tags$td(class = cls, fl_num(val))
    })
    tags$tr(class = if (is_dummy[i]) "fl-dummy-row" else NULL, tags$td(row_names[i]), cells)
  })
  div(class = "fl-grid-wrap", tags$table(class = "fl-out", tags$thead(hdr), tags$tbody(rows)))
}

fl_assignment_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      step_h(1, "Machines and locations"),
      numericInput(ns("m"), "Number of machines", value = 4, min = 2, max = 8, step = 1),
      numericInput(ns("k"), lab("Number of locations", "There must be at least as many locations as machines. Extra locations stay empty."), value = 5, min = 2, max = 8, step = 1),
      textInput(ns("mach_names"), lab("Machine names", "Separate the names with commas."), value = "M1, M2, M3, M4"),
      textInput(ns("loc_names"), lab("Location names", "Separate the names with commas."), value = "L1, L2, L3, L4, L5"),
      p("Then fill in the cost table on the right."),
      actionButton(ns("reset"), "Reset sample", class = "btn-default btn-sm"),
      run_ui(ns)
    ),
    mainPanel(
      width = 8,
      h4(class = "fl-h", lab_h("Cost of each machine at each location", "For example the handling cost per hour. Type M if a machine cannot stand at a location.")),
      p("Type ", strong("M"), " where a machine is not allowed."),
      uiOutput(ns("cost_grid")),
      result_panel(
        ns, guide("Which machine should go to which location so that the total cost is as small as possible?",
                  "The Hungarian method checks all possible matches and finds the cheapest one. Every machine gets exactly one location.",
                  list("Enter the machines and the locations.", "Fill in the cost of every match in the table above, M for not allowed.", "Press Run."),
                  list(c("M", "Not allowed", "a very large cost, so this match is never chosen"),
                       c("Dum", "Dummy machine", "stands for an empty location, its cost is 0"))),
        uiOutput(ns("summary_note")),
        conditionalPanel(sprintf("output['%s']", ns("solved")),
          h4(class = "fl-h", "Best assignment"),
          tableOutput(ns("assign_table")),
          h4(class = "fl-h", "The chosen cells in the cost table"),
          uiOutput(ns("highlight_mat"))))
    )
  )
}

fl_assignment_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- reactiveValues(tick = 0L)        # part of the cell ids, so Reset really brings back the sample

    observeEvent(input$reset, {
      updateNumericInput(session, "m", value = 4)
      updateNumericInput(session, "k", value = 5)
      updateTextInput(session, "mach_names", value = "M1, M2, M3, M4")
      updateTextInput(session, "loc_names", value = "L1, L2, L3, L4, L5")
      rv$tick <- rv$tick + 1L
    })

    m_val <- reactive(max(2L, min(8L, as.integer(req(input$m)))))
    k_val <- reactive(max(2L, min(8L, as.integer(req(input$k)))))
    m_names <- reactive(fl_parse_names(input$mach_names, m_val(), "M"))
    k_names <- reactive(fl_parse_names(input$loc_names, k_val(), "L"))

    output$cost_grid <- renderUI({
      rv$tick
      fl_matrix_grid_ui(ns, paste0("asg", rv$tick), m_names(), k_names(), fl_asgn_sample, input, text_mode = TRUE)
    })

    sol <- eventReactive(input$run, {
      m <- m_val(); k <- k_val()
      raw <- matrix("", nrow = m, ncol = k)
      for (i in seq_len(m)) {
        for (j in seq_len(k)) {
          v <- input[[paste0("asg", rv$tick, "_", i, "_", j)]]
          raw[i, j] <- if (is.null(v)) {
            if (i <= nrow(fl_asgn_sample) && j <= ncol(fl_asgn_sample)) fl_asgn_sample[i, j] else "10"
          } else v
        }
      }
      cmat <- fl_parse_assign_matrix(raw)
      validate(need(!anyNA(cmat), "Every cell must be a non-negative number or M."),
               need(all(cmat[is.finite(cmat)] >= 0), "Costs must be non-negative (or M)."))
      fl_solve_assignment(cmat, m_names(), k_names())
    })

    run_server(input, output, sol)
    output$solved <- reactive(isTRUE(sol()$ok))
    outputOptions(output, "solved", suspendWhenHidden = FALSE)

    output$summary_note <- renderUI({
      s <- sol()
      if (!s$ok) return(div(class = "problem", strong("No solution"), br(), s$msg))
      real <- s$pairs[!s$is_dummy, ]
      free <- s$pairs[["Assigned location"]][s$is_dummy]
      answer(sprintf("Place %s. The total cost is %s.", paste(real$Machine, "at", real[["Assigned location"]], collapse = ", "), fl_num(s$total_cost)),
             if (length(free)) paste0("Left empty: ", paste(free, collapse = ", "), ". There are more locations than machines, so dummy machines with cost 0 were added."))
    })

    output$assign_table <- renderTable({
      s <- sol(); req(s$ok)
      out <- s$pairs; out$Cost <- fl_num(out$Cost); out
    })

    output$highlight_mat <- renderUI({
      s <- sol(); req(s$ok)
      fl_assign_matrix_html(s$padded, s$row_names, s$loc_names, s$assign_col, s$is_dummy)
    })
  })
}


# ############################################################
# 4. PAIRWISE EXCHANGE (CRAFT IDEA)
# ############################################################

fl_craft_sample_coords <- data.frame(
  name = c("A", "B", "C", "D", "E"),
  x    = c(1, 3, 5, 7, 3),
  y    = c(1, 1, 1, 1, 3),
  stringsAsFactors = FALSE
)

fl_craft_sample_flow <- matrix(c(
   0,  5,  5, 60,  5,
   5,  0, 50,  5, 45,
   5, 50,  0,  5, 55,
  60,  5,  5,  0, 40,
   5, 45, 55, 40,  0
), nrow = 5, byrow = TRUE)

fl_rectilinear_cost <- function(coords, flow) {
  dx <- abs(outer(coords$x, coords$x, "-"))
  dy <- abs(outer(coords$y, coords$y, "-"))
  sum(flow * (dx + dy))
}

fl_craft_solve <- function(coords, flow, max_iter = 50L) {
  n <- nrow(coords)
  cur <- coords
  cur_cost <- fl_rectilinear_cost(cur, flow)
  init_cost <- cur_cost
  iterations <- list(); summary_rows <- list()

  for (iter in seq_len(max_iter)) {
    cand_list <- list()
    best_cost <- cur_cost; best_pair <- NULL

    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        swapped <- cur
        swapped[c(i, j), c("x", "y")] <- swapped[c(j, i), c("x", "y")]
        c_new <- fl_rectilinear_cost(swapped, flow)
        cand_list[[length(cand_list) + 1L]] <- data.frame(
          i = i, j = j,
          Pair = paste0(cur$name[i], " <-> ", cur$name[j]),
          `Candidate cost` = c_new,
          Saving = cur_cost - c_new,
          check.names = FALSE, stringsAsFactors = FALSE
        )
        if (c_new < best_cost - 1e-9) {
          best_cost <- c_new; best_pair <- c(i, j)
        }
      }
    }

    cand_df <- do.call(rbind, cand_list)
    cand_df <- cand_df[order(cand_df$`Candidate cost`, cand_df$i, cand_df$j), , drop = FALSE]
    rownames(cand_df) <- NULL

    if (!is.null(best_pair)) {
      bi <- best_pair[1]; bj <- best_pair[2]
      cand_df$Decision <- ifelse(cand_df$i == bi & cand_df$j == bj, "Best exchange (applied)", "")
      prev_cost <- cur_cost
      cur[c(bi, bj), c("x", "y")] <- cur[c(bj, bi), c("x", "y")]
      cur_cost <- best_cost
      pair_lbl <- paste0(cur$name[bi], " <-> ", cur$name[bj])
      summary_rows[[length(summary_rows) + 1L]] <- data.frame(
        Iteration = iter, `Exchange applied` = pair_lbl,
        `Cost before` = prev_cost, `Cost after` = cur_cost,
        Saving = prev_cost - cur_cost,
        check.names = FALSE, stringsAsFactors = FALSE
      )
      iterations[[iter]] <- list(iter = iter, start_cost = prev_cost, end_cost = cur_cost,
                                 chosen = pair_lbl, improved = TRUE, candidates = cand_df)
    } else {
      cand_df$Decision <- "No improvement"
      iterations[[iter]] <- list(iter = iter, start_cost = cur_cost, end_cost = cur_cost,
                                 chosen = "None (stop)", improved = FALSE, candidates = cand_df)
      break
    }
  }

  summary_df <- if (length(summary_rows) > 0) do.call(rbind, summary_rows) else
    data.frame(Iteration = integer(0), `Exchange applied` = character(0),
               `Cost before` = numeric(0), `Cost after` = numeric(0), Saving = numeric(0),
               check.names = FALSE, stringsAsFactors = FALSE)

  list(init_coords = coords, final_coords = cur, init_cost = init_cost,
       final_cost = cur_cost, iterations = iterations, summary = summary_df)
}

fl_plot_layout <- function(coords, flow, main_title) {
  n <- nrow(coords)
  xr <- range(coords$x); yr <- range(coords$y)
  pad_x <- max(diff(xr) * 0.25, 1); pad_y <- max(diff(yr) * 0.25, 1)
  plot(coords$x, coords$y, type = "n",
       xlim = c(xr[1] - pad_x, xr[2] + pad_x), ylim = c(yr[1] - pad_y, yr[2] + pad_y),
       xlab = "x", ylab = "y", main = main_title)
  grid()
  sym_flow <- flow + t(flow)
  max_f <- max(sym_flow[upper.tri(sym_flow)], 0)
  if (max_f > 0) {
    for (i in 1:(n - 1)) for (j in (i + 1):n) {
      w <- sym_flow[i, j]
      if (w > 0) segments(coords$x[i], coords$y[i], coords$x[j], coords$y[j],
                          lwd = 0.8 + 3.5 * (w / max_f), col = "#94a3b8")
    }
  }
  points(coords$x, coords$y, pch = 21, bg = "#0f766e", col = "#ffffff", cex = 3.0, lwd = 2)
  text(coords$x, coords$y, labels = coords$name, col = "#ffffff", font = 2, cex = 0.95)
}

fl_craft_ui <- function(id) {
  ns <- NS(id)
  sidebarLayout(
    sidebarPanel(
      width = 4,
      step_h(1, "Current layout"),
      numericInput(ns("n"), "Number of departments", value = 5, min = 3, max = 8, step = 1),
      p(lab_h("Centre of each department", "x and y are the coordinates of the middle point (centroid) of the department on the floor plan.")),
      uiOutput(ns("coord_inputs")),
      p("Then fill in the flow table on the right."),
      actionButton(ns("reset"), "Reset sample", class = "btn-default btn-sm"),
      run_ui(ns)
    ),
    mainPanel(
      width = 8,
      h4(class = "fl-h", lab_h("Flow between departments", "Amount of material (or number of trips) from the department in the row to the department in the column. If a unit costs different amounts, enter flow x cost.")),
      uiOutput(ns("flow_grid")),
      result_panel(
        ns, guide("Which departments should change places to reduce the cost of moving material?",
                  "The CRAFT idea: try every swap of two departments, do the best one, and repeat until no swap helps. The result is a good layout, but not always the very best one.",
                  list("Enter the centre of every department.", "Fill in the flow between the departments.", "Press Run."),
                  list(c("x, y", "Centre", "coordinates of the middle of a department"),
                       c("Flow", "Flow", "material moved from one department to another"),
                       c("d", "Rectilinear distance", "distance along the aisles: |x\u2081 \u2013 x\u2082| + |y\u2081 \u2013 y\u2082|"))),
        uiOutput(ns("summary_note")),
        plotOutput(ns("layout_plot"), height = "320px"),
        p("Thicker lines mean more flow between two departments."),
        h4(class = "fl-h", "Swaps that were made"),
        tableOutput(ns("iter_summary")),
        h4(class = "fl-h", "Centre of each department before and after"),
        tableOutput(ns("centroid_table")),
        tags$details(tags$summary("Show all swaps that were tried"), uiOutput(ns("all_iterations_ui"))))
    )
  )
}

fl_craft_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- reactiveValues(tick = 0L)        # part of the cell ids, so Reset really brings back the sample

    observeEvent(input$reset, {
      updateNumericInput(session, "n", value = 5)
      rv$tick <- rv$tick + 1L
    })

    n_dept <- reactive(max(3L, min(8L, as.integer(req(input$n)))))

    output$coord_inputs <- renderUI({
      rv$tick; n <- n_dept()
      lapply(seq_len(n), function(i) {
        def_n <- if (i <= nrow(fl_craft_sample_coords)) fl_craft_sample_coords$name[i] else LETTERS[i]
        def_x <- if (i <= nrow(fl_craft_sample_coords)) fl_craft_sample_coords$x[i] else ((i - 1) %% 3) * 2 + 1
        def_y <- if (i <= nrow(fl_craft_sample_coords)) fl_craft_sample_coords$y[i] else ((i - 1) %/% 3) * 2 + 1
        kn <- isolate(input[[paste0("cn", rv$tick, "_", i)]])
        kx <- isolate(input[[paste0("cx", rv$tick, "_", i)]])
        ky <- isolate(input[[paste0("cy", rv$tick, "_", i)]])
        fluidRow(
          column(4, textInput(ns(paste0("cn", rv$tick, "_", i)), if (i == 1) "Dept" else NULL,
                              value = if (!is.null(kn)) kn else def_n)),
          column(4, numericInput(ns(paste0("cx", rv$tick, "_", i)), if (i == 1) "x" else NULL,
                                 value = if (!is.null(kx)) kx else def_x)),
          column(4, numericInput(ns(paste0("cy", rv$tick, "_", i)), if (i == 1) "y" else NULL,
                                 value = if (!is.null(ky)) ky else def_y))
        )
      })
    })

    dept_names <- reactive({
      make.unique(vapply(seq_len(n_dept()), function(i) {
        v <- input[[paste0("cn", rv$tick, "_", i)]]
        if (is.null(v) || !nzchar(trimws(v))) {
          if (i <= nrow(fl_craft_sample_coords)) fl_craft_sample_coords$name[i] else LETTERS[i]
        } else trimws(v)
      }, character(1)))
    })

    coords <- reactive({
      n <- n_dept()
      xv <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("cx", rv$tick, "_", i)]]
        if (is.null(v)) (if (i <= nrow(fl_craft_sample_coords)) fl_craft_sample_coords$x[i] else ((i - 1) %% 3) * 2 + 1)
        else as.numeric(v)
      }, numeric(1))
      yv <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("cy", rv$tick, "_", i)]]
        if (is.null(v)) (if (i <= nrow(fl_craft_sample_coords)) fl_craft_sample_coords$y[i] else ((i - 1) %/% 3) * 2 + 1)
        else as.numeric(v)
      }, numeric(1))
      validate(need(!anyNA(xv) && !anyNA(yv), "Enter numeric (x, y) coordinates for every department."))
      data.frame(name = dept_names(), x = xv, y = yv, stringsAsFactors = FALSE)
    })

    output$flow_grid <- renderUI({
      rv$tick; nm <- dept_names()
      fl_matrix_grid_ui(ns, paste0("cf", rv$tick), nm, nm, fl_craft_sample_flow, input, zero_diag = TRUE)
    })

    res <- eventReactive(input$run, {
      c_df <- coords(); n <- nrow(c_df)
      flow <- fl_read_num_matrix(input, paste0("cf", rv$tick), n, n, fl_craft_sample_flow, zero_diag = TRUE)
      validate(need(!anyNA(flow) && all(flow >= 0), "All flows must be non-negative numbers."))
      list(sol = fl_craft_solve(c_df, flow), flow = flow)
    })

    run_server(input, output, res)
    output$summary_note <- renderUI({
      s <- res()$sol; n <- nrow(s$summary)
      if (n == 0) return(answer("Keep the current layout: no swap of two departments reduces the cost.", sprintf("Handling cost: %s.", fl_num(s$init_cost))))
      answer(sprintf("Swap %s. The handling cost falls from %s to %s.", paste(gsub(" <-> ", " and ", s$summary[["Exchange applied"]], fixed = TRUE), collapse = ", then "),
                     fl_num(s$init_cost), fl_num(s$final_cost)),
             sprintf("Saving: %s (%s%%) with %d swap%s.", fl_num(s$init_cost - s$final_cost), fl_num(100 * (1 - s$final_cost / s$init_cost), 1), n, if (n == 1) "" else "s"))
    })

    output$layout_plot <- renderPlot({
      r <- res(); s <- r$sol
      par(mfrow = c(1, 2), mar = c(4.2, 4.2, 3, 1.5))
      fl_plot_layout(s$init_coords, r$flow, paste0("Initial layout (cost = ", fl_num(s$init_cost), ")"))
      fl_plot_layout(s$final_coords, r$flow, paste0("Final layout (cost = ", fl_num(s$final_cost), ")"))
    })

    output$iter_summary <- renderTable({
      s <- res()$sol
      if (nrow(s$summary) == 0) return(data.frame(Message = "No swap reduces the cost."))
      out <- s$summary
      out$`Cost before` <- fl_num(out$`Cost before`)
      out$`Cost after`  <- fl_num(out$`Cost after`)
      out$Saving        <- fl_num(out$Saving)
      out
    })

    output$centroid_table <- renderTable({
      s <- res()$sol
      data.frame(
        Department = s$final_coords$name,
        `Initial (x, y)` = sprintf("(%s, %s)", fl_num(s$init_coords$x), fl_num(s$init_coords$y)),
        `Final (x, y)` = sprintf("(%s, %s)", fl_num(s$final_coords$x), fl_num(s$final_coords$y)),
        check.names = FALSE
      )
    })

    output$all_iterations_ui <- renderUI({
      s <- res()$sol
      lapply(s$iterations, function(it) {
        cand <- it$candidates
        hdr <- tags$tr(tags$th("Candidate exchange"), tags$th("Candidate cost"),
                       tags$th("Saving"), tags$th("Decision"))
        rows <- lapply(seq_len(nrow(cand)), function(r) {
          is_best <- identical(cand$Decision[r], "Best exchange (applied)")
          tags$tr(
            class = if (is_best) "fl-best-row" else NULL,
            tags$td(cand$Pair[r]),
            tags$td(fl_num(cand$`Candidate cost`[r])),
            tags$td(fl_num(cand$Saving[r])),
            tags$td(cand$Decision[r])
          )
        })
        title_txt <- if (it$improved) {
          sprintf("Iteration %d (start cost: %s -> applied %s, new cost: %s)",
                  it$iter, fl_num(it$start_cost), it$chosen, fl_num(it$end_cost))
        } else {
          sprintf("Iteration %d (current cost: %s, no exchange reduces the cost, stop)",
                  it$iter, fl_num(it$start_cost))
        }
        tagList(
          h5(class = "fl-h", title_txt),
          div(class = "fl-grid-wrap", tags$table(class = "fl-out", tags$thead(hdr), tags$tbody(rows)))
        )
      })
    })
  })
}


# ############################################################
# 5. MAIN MENU (app.R calls these two functions)
# ############################################################

facility_layout_ui <- function(id) {
  ns <- NS(id)
  tagList(
    fl_css,
    fl_banner("Facility Layout",
              "How should machines and departments be arranged so that moving material costs as little as possible?"),
    tabsetPanel(
      tabPanel("From-to chart", fl_from_to_ui(ns("from_to"))),
      tabPanel("Assignment model (Hungarian)", fl_assignment_ui(ns("assignment"))),
      tabPanel("Pairwise exchange (CRAFT)", fl_craft_ui(ns("craft")))
    )
  )
}

facility_layout_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    fl_from_to_server("from_to")
    fl_assignment_server("assignment")
    fl_craft_server("craft")
  })
}
