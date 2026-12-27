# ============================================================
# FACILITY LOCATION (Assignment 4)
# File location: R/facility_location.R
# Functions used by app.R: facility_location_ui and facility_location_server
#
# CONTENTS
#   1. Shared helpers               CSS, banner, number formatting
#   2. Weighted factor rating       Factors, weights, scores, weighted totals & ranking
#   3. Break-even analysis          Total cost lines, crossover volumes & cheapest site at Q
#   4. Load-distance & COG          Rectilinear or Euclidean LD scores & centre of gravity
#   5. Single new facility          Weighted median (rectilinear) & Weiszfeld (Euclidean)
#   6. Main menu                    facility_location_ui and facility_location_server
# ============================================================
library(shiny)


# ############################################################
# 1. SHARED HELPERS
# ############################################################

loc_css <- tags$style(HTML("
  .loc-banner{background:linear-gradient(120deg,#0f766e,#14b8a6);color:#fff;padding:18px 24px;
              border-radius:12px;margin:14px 0 16px 0;}
  .loc-banner h2{margin:0 0 4px 0;font-size:24px;font-weight:700;}
  .loc-banner p{margin:0;opacity:.92;}
  .loc-note{background:#ecfdf5;border-left:4px solid #14b8a6;padding:8px 12px;margin:8px 0 14px 0;
            border-radius:4px;color:#134e4a;}
  .loc-warn{background:#fffbeb;border-left:4px solid #f59e0b;padding:8px 12px;margin:8px 0 14px 0;
            border-radius:4px;color:#78350f;}
  .loc-h{margin-top:20px;color:#134e4a;font-weight:600;}
  .loc-grid-wrap{overflow-x:auto;margin-bottom:12px;}
  table.loc-in{border-collapse:collapse;font-size:13px;}
  table.loc-in th{background:#f0fdfa;color:#134e4a;padding:5px 7px;text-align:center;
                  border:1px solid #cbd5e1;font-weight:600;white-space:nowrap;}
  table.loc-in td{padding:3px;border:1px solid #e2e8f0;text-align:center;}
  table.loc-in input{padding:3px 6px !important;height:28px !important;font-size:12px !important;margin:0 auto;}
  table.loc-in .form-group{margin-bottom:0 !important;}
  table.loc-out{border-collapse:collapse;width:auto;min-width:50%;font-size:13px;margin-bottom:14px;}
  table.loc-out th{background:#f0fdfa;color:#134e4a;padding:6px 10px;border:1px solid #cbd5e1;
                   text-align:right;font-weight:600;white-space:nowrap;}
  table.loc-out th:first-child{text-align:left;}
  table.loc-out td{padding:6px 10px;border:1px solid #e2e8f0;text-align:right;white-space:nowrap;}
  table.loc-out td:first-child{text-align:left;font-weight:600;background:#f8fafc;}
  table.loc-out tr.loc-tot-row td{font-weight:700;background:#f0fdfa;border-top:2px solid #0f766e;}
  table.loc-out tr.loc-best-row td{background:#ccfbf1 !important;font-weight:700;color:#134e4a;}
  table.loc-out tr.loc-med-row td{background:#fef3c7 !important;font-weight:700;color:#92400e;}
"))

loc_banner <- function(title, subtitle) {
  div(class = "loc-banner", h2(title), p(subtitle))
}

loc_num <- function(x, digits = 2) {
  vapply(x, function(v) {
    if (is.na(v)) return("")
    if (is.infinite(v)) return("Inf")
    s <- formatC(round(v, digits) + 0, format = "f", digits = digits)
    if (grepl("\\.", s)) s <- sub("\\.?0+$", "", s)
    s
  }, character(1))
}

loc_parse_names <- function(txt, n, prefix = "Site ") {
  parts <- if (is.null(txt) || !nzchar(trimws(txt))) character(0)
           else trimws(strsplit(txt, ",", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  out <- paste0(prefix, LETTERS[seq_len(n)])
  k <- min(length(parts), n)
  if (k > 0) out[1:k] <- parts[1:k]
  make.unique(out)
}


# ############################################################
# 2. WEIGHTED FACTOR RATING
# ############################################################

loc_wfr_sample_factors <- data.frame(
  factor = c("Proximity to market", "Labor availability", "Transportation access",
             "Utility & land cost", "Quality of life", "Tax incentives",
             "Supplier network", "Expansion room", "Safety", "Climate"),
  weight = c(0.30, 0.25, 0.20, 0.15, 0.10, 0.10, 0.10, 0.10, 0.10, 0.10),
  stringsAsFactors = FALSE
)

loc_wfr_sample_scores <- matrix(c(
  85, 70, 90, 75, 80, 65,
  75, 90, 65, 80, 70, 85,
  80, 85, 75, 70, 85, 80,
  65, 80, 85, 90, 75, 70,
  90, 75, 70, 80, 85, 75,
  70, 80, 75, 85, 70, 80,
  80, 75, 80, 70, 75, 80,
  75, 85, 70, 80, 80, 75,
  85, 80, 85, 75, 80, 85,
  80, 75, 80, 85, 75, 70
), nrow = 10, ncol = 6, byrow = TRUE)

loc_wfr_calc <- function(factors, weights, scores, site_names, normalize = TRUE) {
  w_sum <- sum(weights)
  w_eff <- if (normalize) weights / w_sum else weights
  weighted_mat <- sweep(scores, 1, w_eff, "*")
  totals <- colSums(weighted_mat)
  ranks <- rank(-totals, ties.method = "min")
  ranking <- data.frame(Rank = as.integer(ranks), Site = site_names, `Weighted score` = totals,
                        check.names = FALSE, stringsAsFactors = FALSE)
  ranking <- ranking[order(ranking$Rank, ranking$Site), , drop = FALSE]
  rownames(ranking) <- NULL
  list(factors = factors, eff_weights = w_eff, w_sum = w_sum, scores = scores,
       weighted_mat = weighted_mat, totals = totals, ranks = ranks,
       ranking = ranking, site_names = site_names)
}

loc_wfr_ui <- function(ns) {
  sidebarLayout(
    sidebarPanel(
      width = 4,
      numericInput(ns("wfr_nf"), "Number of factors", value = 5, min = 2, max = 10, step = 1),
      numericInput(ns("wfr_ns"), "Number of candidate sites", value = 3, min = 2, max = 6, step = 1),
      textInput(ns("wfr_sites"), "Site names (comma-separated)", value = "Site A, Site B, Site C"),
      checkboxInput(ns("wfr_norm"), "Normalize weights to sum to 1", value = TRUE),
      actionButton(ns("wfr_reset"), "Reset sample", class = "btn-default btn-sm")
    ),
    mainPanel(
      width = 8,
      h4(class = "loc-h", "Factors, weights and site scores"),
      uiOutput(ns("wfr_grid")),
      uiOutput(ns("wfr_note")),
      h4(class = "loc-h", "Site ranking"),
      uiOutput(ns("wfr_rank_table")),
      h4(class = "loc-h", "Weighted scores by factor"),
      uiOutput(ns("wfr_detail_table")),
      plotOutput(ns("wfr_plot"), height = "280px")
    )
  )
}


# ############################################################
# 3. BREAK-EVEN ANALYSIS
# ############################################################

loc_be_sample <- data.frame(
  site = c("Site A", "Site B", "Site C", "Site D", "Site E", "Site F"),
  fc   = c(100000, 150000, 225000, 280000, 320000, 360000),
  vc   = c(45, 25, 15, 12, 10, 8),
  stringsAsFactors = FALSE
)

loc_be_calc <- function(sites, fc, vc, Q) {
  n <- length(sites)
  cross_list <- list()
  for (i in 1:(n - 1)) {
    for (j in (i + 1):n) {
      if (abs(vc[i] - vc[j]) > 1e-12) {
        q_int <- (fc[j] - fc[i]) / (vc[i] - vc[j])
        if (q_int > 1e-9) {
          tc_int <- fc[i] + vc[i] * q_int
          on_env <- abs(tc_int - min(fc + vc * q_int)) <= 1e-5 * max(1, abs(tc_int))
          cross_list[[length(cross_list) + 1L]] <- data.frame(
            Pair = paste(sites[i], "vs.", sites[j]),
            `Crossover volume Q` = q_int,
            `Total cost at Q` = tc_int,
            `On lower envelope` = ifelse(on_env, "Yes", "No"),
            active = on_env,
            check.names = FALSE, stringsAsFactors = FALSE
          )
        }
      }
    }
  }
  crossovers <- if (length(cross_list) > 0) {
    df <- do.call(rbind, cross_list)
    df <- df[order(df$`Crossover volume Q`), , drop = FALSE]
    rownames(df) <- NULL; df
  } else {
    data.frame(Pair = character(0), `Crossover volume Q` = numeric(0),
               `Total cost at Q` = numeric(0), `On lower envelope` = character(0),
               active = logical(0), check.names = FALSE, stringsAsFactors = FALSE)
  }

  active_pts <- sort(unique(round(crossovers$`Crossover volume Q`[crossovers$active], 8)))
  breaks <- c(0, active_pts, Inf)
  range_rows <- list()
  for (r in seq_len(length(breaks) - 1L)) {
    lo <- breaks[r]; hi <- breaks[r + 1L]
    mid <- if (is.finite(hi)) (lo + hi) / 2 else max(lo * 1.5, lo + 1000, Q + 1000)
    tcs <- fc + vc * mid
    lbl <- paste(sites[which(abs(tcs - min(tcs)) <= 1e-6 * max(1, min(tcs)))], collapse = " / ")
    if (length(range_rows) > 0 && identical(range_rows[[length(range_rows)]]$winner, lbl)) {
      range_rows[[length(range_rows)]]$hi <- hi
    } else {
      range_rows[[length(range_rows) + 1L]] <- list(lo = lo, hi = hi, winner = lbl)
    }
  }
  ranges_df <- do.call(rbind, lapply(range_rows, function(rr) {
    data.frame(`Volume from` = rr$lo, `Volume to` = rr$hi, `Cheapest site` = rr$winner,
               check.names = FALSE, stringsAsFactors = FALSE)
  }))

  tc_q <- fc + vc * Q
  min_tc <- min(tc_q)
  is_best <- abs(tc_q - min_tc) <= 1e-6 * max(1, abs(min_tc))
  eval_df <- data.frame(
    Site = sites, `Fixed cost` = fc, `Variable cost` = vc,
    `Total cost at Q` = tc_q, Cheapest = ifelse(is_best, "Cheapest", ""),
    check.names = FALSE, stringsAsFactors = FALSE
  )

  list(sites = sites, fc = fc, vc = vc, Q = Q, crossovers = crossovers,
       ranges = ranges_df, eval = eval_df, best_sites = sites[is_best],
       min_tc = min_tc, active_pts = active_pts)
}

loc_be_ui <- function(ns) {
  sidebarLayout(
    sidebarPanel(
      width = 4,
      numericInput(ns("be_ns"), "Number of candidate sites", value = 3, min = 2, max = 6, step = 1),
      numericInput(ns("be_Q"), "Given volume (Q)", value = 5000, min = 0, step = 100),
      uiOutput(ns("be_inputs")),
      actionButton(ns("be_reset"), "Reset sample", class = "btn-default btn-sm")
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("be_note")),
      plotOutput(ns("be_plot"), height = "340px"),
      h4(class = "loc-h", textOutput(ns("be_eval_title"))),
      uiOutput(ns("be_eval_table")),
      fluidRow(
        column(6, h4(class = "loc-h", "Cheapest site by volume range"), tableOutput(ns("be_ranges_table"))),
        column(6, h4(class = "loc-h", "Crossover volumes"), tableOutput(ns("be_cross_table")))
      )
    )
  )
}


# ############################################################
# 4. LOAD-DISTANCE AND CENTRE OF GRAVITY
# ############################################################

loc_sample_pts <- data.frame(
  name = paste0("P", 1:12),
  x    = c(2, 5, 8, 3, 9, 6, 1, 7, 4, 10, 5, 8),
  y    = c(3, 8, 2, 7, 6, 4, 1, 9, 5,  3, 2, 7),
  w    = c(150, 220, 180, 120, 260, 140, 90, 160, 110, 200, 130, 175),
  stringsAsFactors = FALSE
)

loc_sample_cands <- data.frame(
  name = paste("Site", LETTERS[1:8]),
  x    = c(4, 6, 7.5, 5, 3, 8, 6.5, 5.5),
  y    = c(4, 5, 4.5, 7, 5, 3, 6.0, 3.5),
  stringsAsFactors = FALSE
)

loc_dist_vec <- function(x, y, px, py, metric = "rectilinear") {
  if (metric == "rectilinear") abs(x - px) + abs(y - py) else sqrt((x - px)^2 + (y - py)^2)
}

loc_cog_calc <- function(pts) {
  W <- sum(pts$w)
  c(x = sum(pts$w * pts$x) / W, y = sum(pts$w * pts$y) / W, W = W)
}

loc_ld_calc <- function(pts, cands, metric = "rectilinear") {
  cog <- loc_cog_calc(pts)
  cand_scores <- vapply(seq_len(nrow(cands)), function(j) {
    sum(pts$w * loc_dist_vec(cands$x[j], cands$y[j], pts$x, pts$y, metric))
  }, numeric(1))
  cog_score <- sum(pts$w * loc_dist_vec(cog["x"], cog["y"], pts$x, pts$y, metric))

  rank_df <- data.frame(
    Rank = as.integer(rank(cand_scores, ties.method = "min")),
    Site = cands$name, x = cands$x, y = cands$y,
    `Load-distance score` = cand_scores,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  rank_df <- rank_df[order(rank_df$Rank, rank_df$Site), , drop = FALSE]
  rownames(rank_df) <- NULL
  list(pts = pts, cands = cands, metric = metric, cog = cog,
       cog_score = cog_score, ranking = rank_df)
}

loc_ld_ui <- function(ns) {
  sidebarLayout(
    sidebarPanel(
      width = 4,
      radioButtons(ns("ld_metric"), "Distance metric",
                   choices = c("Rectilinear (|x - x_i| + |y - y_i|)" = "rectilinear",
                               "Euclidean (straight-line)" = "euclidean")),
      hr(),
      numericInput(ns("ld_np"), "Number of existing points", value = 5, min = 2, max = 12, step = 1),
      uiOutput(ns("ld_pts_ui")),
      hr(),
      numericInput(ns("ld_nc"), "Number of candidate sites", value = 3, min = 1, max = 8, step = 1),
      uiOutput(ns("ld_cands_ui")),
      actionButton(ns("ld_reset"), "Reset sample", class = "btn-default btn-sm")
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("ld_note")),
      plotOutput(ns("ld_plot"), height = "350px"),
      h4(class = "loc-h", "Load-distance scores of candidate sites"),
      uiOutput(ns("ld_rank_table")),
      h4(class = "loc-h", "Centre of gravity calculation"),
      uiOutput(ns("ld_cog_table"))
    )
  )
}


# ############################################################
# 5. SINGLE NEW FACILITY (WEIGHTED MEDIAN & WEISZFELD)
# ############################################################

loc_weighted_median <- function(names, coord, w) {
  ord <- order(coord)
  nm_s <- names[ord]; c_s <- coord[ord]; w_s <- w[ord]
  cw <- cumsum(w_s); W <- sum(w_s); half <- W / 2
  idx <- which(cw >= half - 1e-12)[1]
  exact_tie <- (abs(cw[idx] - half) <= 1e-9) && (idx < length(c_s))
  opt_val <- c_s[idx]
  opt_hi  <- if (exact_tie) c_s[idx + 1L] else c_s[idx]

  note <- rep("", length(c_s))
  if (exact_tie) {
    note[idx] <- "CW = W/2 (lower bound)"; note[idx + 1L] <- "Upper bound"
  } else {
    note[idx] <- "First CW >= W/2"
  }

  tab <- data.frame(
    Point = nm_s, Coordinate = c_s, Weight = w_s,
    `Cumulative weight` = cw, Status = note,
    check.names = FALSE, stringsAsFactors = FALSE
  )
  list(table = tab, opt = opt_val, opt_hi = opt_hi, exact_tie = exact_tie,
       half_weight = half, total_weight = W, med_idx = if (exact_tie) c(idx, idx + 1L) else idx)
}

loc_weiszfeld_solve <- function(pts, tol = 1e-4, max_iter = 100L) {
  px <- pts$x; py <- pts$y; w <- pts$w; W <- sum(w)
  x <- sum(w * px) / W; y <- sum(w * py) / W
  eval_cost <- function(cx, cy) sum(w * sqrt((cx - px)^2 + (cy - py)^2))

  rows <- list(data.frame(Iteration = 0L, x = x, y = y,
                          `Euclidean cost` = eval_cost(x, y), `Step size` = NA_real_,
                          Note = "Start (Centre of Gravity)",
                          check.names = FALSE, stringsAsFactors = FALSE))
  converged <- FALSE; stop_note <- "Reached maximum iterations"

  for (k in seq_len(max_iter)) {
    d <- sqrt((x - px)^2 + (y - py)^2)
    hit <- which(d < 1e-10)
    if (length(hit) > 0) {
      m <- hit[1]; other <- setdiff(seq_along(px), hit)      # points on the same spot act as one point
      wm <- sum(w[hit])
      if (length(other) == 0) { converged <- TRUE; stop_note <- "Optimal at existing point"; break }
      dm <- sqrt((px[m] - px[other])^2 + (py[m] - py[other])^2)
      rx <- sum(w[other] * (px[other] - px[m]) / dm)
      ry <- sum(w[other] * (py[other] - py[m]) / dm)
      R_norm <- sqrt(rx^2 + ry^2)
      if (R_norm <= wm + 1e-10) {
        converged <- TRUE
        stop_note <- paste0("Optimal at existing point ", pts$name[m])
        rows[[length(rows) + 1L]] <- data.frame(Iteration = k, x = px[m], y = py[m],
                                                `Euclidean cost` = eval_cost(px[m], py[m]),
                                                `Step size` = 0, Note = stop_note,
                                                check.names = FALSE, stringsAsFactors = FALSE)
        break
      }
      gamma <- sum(w[other] / dm)
      x_new <- px[m] + max(0, 1 - wm / R_norm) * rx / gamma
      y_new <- py[m] + max(0, 1 - wm / R_norm) * ry / gamma
    } else {
      inv_d <- w / d; denom <- sum(inv_d)
      x_new <- sum(inv_d * px) / denom
      y_new <- sum(inv_d * py) / denom
    }

    step <- sqrt((x_new - x)^2 + (y_new - y)^2)
    x <- x_new; y <- y_new
    done <- step < tol
    rows[[length(rows) + 1L]] <- data.frame(
      Iteration = k, x = x, y = y, `Euclidean cost` = eval_cost(x, y), `Step size` = step,
      Note = if (done) sprintf("Converged (< %g)", tol) else "",
      check.names = FALSE, stringsAsFactors = FALSE
    )
    if (done) { converged <- TRUE; stop_note <- sprintf("Converged in %d iterations", k); break }
  }

  iter_df <- do.call(rbind, rows)
  list(x = x, y = y, cost = eval_cost(x, y), iterations = iter_df,
       converged = converged, stop_note = stop_note,
       cog = c(x = rows[[1L]]$x, y = rows[[1L]]$y, cost = rows[[1L]]$`Euclidean cost`))
}

loc_single_ui <- function(ns) {
  sidebarLayout(
    sidebarPanel(
      width = 4,
      numericInput(ns("sf_np"), "Number of existing points", value = 5, min = 2, max = 12, step = 1),
      uiOutput(ns("sf_pts_ui")),
      hr(),
      numericInput(ns("sf_tol"), "Weiszfeld tolerance", value = 0.0001, min = 1e-8, max = 0.1, step = 0.0001),
      numericInput(ns("sf_maxit"), "Max iterations", value = 100, min = 5, max = 500, step = 10),
      actionButton(ns("sf_reset"), "Reset sample", class = "btn-default btn-sm")
    ),
    mainPanel(
      width = 8,
      uiOutput(ns("sf_note")),
      plotOutput(ns("sf_map_plot"), height = "340px"),
      h4(class = "loc-h", "Rectilinear minisum: weighted median rule"),
      fluidRow(
        column(6, h5(class = "loc-h", "Sorted x-coordinates"), uiOutput(ns("sf_med_x_table"))),
        column(6, h5(class = "loc-h", "Sorted y-coordinates"), uiOutput(ns("sf_med_y_table")))
      ),
      h4(class = "loc-h", "Euclidean minisum: Weiszfeld iterations (started from Centre of Gravity)"),
      tableOutput(ns("sf_iter_table"))
    )
  )
}


# ############################################################
# 6. MAIN MENU (app.R calls these two functions)
# ############################################################

facility_location_ui <- function(id) {
  ns <- NS(id)
  tagList(
    loc_css,
    loc_banner("Facility Location",
               "Weighted factor rating, break-even analysis, load-distance & centre of gravity, and single new facility."),
    tabsetPanel(
      tabPanel("Weighted factor rating", br(), loc_wfr_ui(ns)),
      tabPanel("Break-even analysis", br(), loc_be_ui(ns)),
      tabPanel("Load-distance & centre of gravity", br(), loc_ld_ui(ns)),
      tabPanel("Single new facility", br(), loc_single_ui(ns))
    )
  )
}

facility_location_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Reset increases the tick; it is part of the cell ids, so the sample values really come back
    # ---------- Weighted factor rating ----------
    wfr_rv <- reactiveValues(tick = 0L)
    observeEvent(input$wfr_reset, {
      updateNumericInput(session, "wfr_nf", value = 5)
      updateNumericInput(session, "wfr_ns", value = 3)
      updateTextInput(session, "wfr_sites", value = "Site A, Site B, Site C")
      updateCheckboxInput(session, "wfr_norm", value = TRUE)
      wfr_rv$tick <- wfr_rv$tick + 1L
    })

    wfr_nf <- reactive(max(2L, min(10L, as.integer(req(input$wfr_nf)))))
    wfr_ns <- reactive(max(2L, min(6L,  as.integer(req(input$wfr_ns)))))
    wfr_snames <- reactive(loc_parse_names(input$wfr_sites, wfr_ns(), "Site "))

    output$wfr_grid <- renderUI({
      wfr_rv$tick; nf <- wfr_nf(); ns_val <- wfr_ns(); sn <- wfr_snames()
      hdr <- tags$tr(tags$th("Factor"), tags$th("Weight"), lapply(sn, tags$th))
      rows <- lapply(seq_len(nf), function(i) {
        kn <- isolate(input[[paste0("wf_n", wfr_rv$tick, "_", i)]])
        kw <- isolate(input[[paste0("wf_w", wfr_rv$tick, "_", i)]])
        cells <- lapply(seq_len(ns_val), function(j) {
          ks <- isolate(input[[paste0("wf_s", wfr_rv$tick, "_", i, "_", j)]])
          tags$td(numericInput(ns(paste0("wf_s", wfr_rv$tick, "_", i, "_", j)), NULL,
                               value = if (!is.null(ks)) ks else loc_wfr_sample_scores[i, j], min = 0, width = "72px"))
        })
        tags$tr(
          tags$td(textInput(ns(paste0("wf_n", wfr_rv$tick, "_", i)), NULL,
                            value = if (!is.null(kn)) kn else loc_wfr_sample_factors$factor[i], width = "170px")),
          tags$td(numericInput(ns(paste0("wf_w", wfr_rv$tick, "_", i)), NULL,
                               value = if (!is.null(kw)) kw else loc_wfr_sample_factors$weight[i], min = 0, step = 0.05, width = "74px")),
          cells
        )
      })
      div(class = "loc-grid-wrap", tags$table(class = "loc-in", tags$thead(hdr), tags$tbody(rows)))
    })

    wfr_res <- reactive({
      nf <- wfr_nf(); ns_val <- wfr_ns(); sn <- wfr_snames()
      facs <- vapply(seq_len(nf), function(i) {
        v <- input[[paste0("wf_n", wfr_rv$tick, "_", i)]]
        if (is.null(v) || !nzchar(trimws(v))) loc_wfr_sample_factors$factor[i] else trimws(v)
      }, character(1))
      wts <- vapply(seq_len(nf), function(i) {
        v <- input[[paste0("wf_w", wfr_rv$tick, "_", i)]]; if (is.null(v)) loc_wfr_sample_factors$weight[i] else as.numeric(v)
      }, numeric(1))
      scores <- matrix(0, nrow = nf, ncol = ns_val)
      for (i in seq_len(nf)) for (j in seq_len(ns_val)) {
        v <- input[[paste0("wf_s", wfr_rv$tick, "_", i, "_", j)]]
        scores[i, j] <- if (is.null(v)) loc_wfr_sample_scores[i, j] else as.numeric(v)
      }
      validate(need(!anyNA(wts) && all(wts >= 0) && sum(wts) > 0, "Weights must be non-negative and not all zero."),
               need(!anyNA(scores) && all(scores >= 0), "All scores must be non-negative numbers."))
      loc_wfr_calc(make.unique(facs), wts, scores, sn, normalize = isTRUE(input$wfr_norm))
    })

    output$wfr_note <- renderUI({
      r <- wfr_res()
      best_sites <- paste(r$ranking$Site[r$ranking$Rank == 1L], collapse = " / ")
      div(class = "loc-note",
          sprintf("Top-ranked site: %s (weighted score = %s; sum of entered weights = %s).",
                  best_sites, loc_num(r$ranking$`Weighted score`[1], 2), loc_num(r$w_sum, 3)))
    })

    output$wfr_rank_table <- renderUI({
      rk <- wfr_res()$ranking
      hdr <- tags$tr(tags$th("Rank"), tags$th("Site"), tags$th("Weighted score"))
      rows <- lapply(seq_len(nrow(rk)), function(i) {
        tags$tr(class = if (rk$Rank[i] == 1L) "loc-best-row" else NULL,
                tags$td(rk$Rank[i]), tags$td(rk$Site[i]), tags$td(loc_num(rk$`Weighted score`[i], 2)))
      })
      div(class = "loc-grid-wrap", tags$table(class = "loc-out", tags$thead(hdr), tags$tbody(rows)))
    })

    output$wfr_detail_table <- renderUI({
      r <- wfr_res(); nf <- length(r$factors); ns_val <- length(r$site_names)
      hdr <- tags$tr(tags$th("Factor"), tags$th("Weight"), lapply(r$site_names, tags$th))
      rows <- lapply(seq_len(nf), function(i) {
        cells <- lapply(seq_len(ns_val), function(j) tags$td(loc_num(r$weighted_mat[i, j], 2)))
        tags$tr(tags$td(r$factors[i]), tags$td(loc_num(r$eff_weights[i], 3)), cells)
      })
      tot_row <- tags$tr(class = "loc-tot-row", tags$td("Total"), tags$td(loc_num(sum(r$eff_weights), 3)),
                         lapply(seq_len(ns_val), function(j) tags$td(loc_num(r$totals[j], 2))))
      div(class = "loc-grid-wrap", tags$table(class = "loc-out", tags$thead(hdr), tags$tbody(rows, tot_row)))
    })

    output$wfr_plot <- renderPlot({
      r <- wfr_res()
      cols <- ifelse(r$ranks == 1L, "#0f766e", "#99d6cd")
      bp <- barplot(r$totals, names.arg = r$site_names, col = cols, border = NA,
                    ylim = c(0, max(r$totals) * 1.18), ylab = "Weighted score",
                    main = "Weighted score by site")
      text(bp, r$totals, labels = loc_num(r$totals, 2), pos = 3, font = 2, col = "#134e4a")
    })

    # ---------- Break-even analysis ----------
    be_rv <- reactiveValues(tick = 0L)
    observeEvent(input$be_reset, {
      updateNumericInput(session, "be_ns", value = 3)
      updateNumericInput(session, "be_Q", value = 5000)
      be_rv$tick <- be_rv$tick + 1L
    })

    be_ns <- reactive(max(2L, min(6L, as.integer(req(input$be_ns)))))

    output$be_inputs <- renderUI({
      be_rv$tick; n <- be_ns()
      lapply(seq_len(n), function(i) {
        kn <- isolate(input[[paste0("be_n", be_rv$tick, "_", i)]])
        kf <- isolate(input[[paste0("be_f", be_rv$tick, "_", i)]])
        kv <- isolate(input[[paste0("be_v", be_rv$tick, "_", i)]])
        fluidRow(
          column(4, textInput(ns(paste0("be_n", be_rv$tick, "_", i)), if (i == 1) "Site" else NULL,
                              value = if (!is.null(kn)) kn else loc_be_sample$site[i])),
          column(4, numericInput(ns(paste0("be_f", be_rv$tick, "_", i)), if (i == 1) "Fixed cost" else NULL,
                                 value = if (!is.null(kf)) kf else loc_be_sample$fc[i], min = 0)),
          column(4, numericInput(ns(paste0("be_v", be_rv$tick, "_", i)), if (i == 1) "Var. cost" else NULL,
                                 value = if (!is.null(kv)) kv else loc_be_sample$vc[i], min = 0))
        )
      })
    })

    be_res <- reactive({
      n <- be_ns()
      req(!is.null(input$be_Q), !is.na(input$be_Q))
      validate(need(input$be_Q >= 0, "Volume Q cannot be negative."))
      sn <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("be_n", be_rv$tick, "_", i)]]; if (is.null(v) || !nzchar(trimws(v))) loc_be_sample$site[i] else trimws(v)
      }, character(1))
      fc <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("be_f", be_rv$tick, "_", i)]]; if (is.null(v)) loc_be_sample$fc[i] else as.numeric(v)
      }, numeric(1))
      vc <- vapply(seq_len(n), function(i) {
        v <- input[[paste0("be_v", be_rv$tick, "_", i)]]; if (is.null(v)) loc_be_sample$vc[i] else as.numeric(v)
      }, numeric(1))
      validate(need(!anyNA(fc) && all(fc >= 0), "Fixed costs must be non-negative."),
               need(!anyNA(vc) && all(vc >= 0), "Variable costs must be non-negative."))
      loc_be_calc(make.unique(sn), fc, vc, input$be_Q)
    })

    output$be_note <- renderUI({
      r <- be_res()
      div(class = "loc-note",
          sprintf("At volume Q = %s, the cheapest site is %s (total cost = %s).",
                  loc_num(r$Q, 0), paste(r$best_sites, collapse = " / "), loc_num(r$min_tc, 2)))
    })

    output$be_plot <- renderPlot({
      r <- be_res()
      max_x <- max(c(r$Q * 1.4, r$active_pts * 1.35, 1000), na.rm = TRUE)
      qx <- seq(0, max_x, length.out = 200)
      tcs <- sapply(seq_along(r$sites), function(i) r$fc[i] + r$vc[i] * qx)
      cols <- c("#0f766e", "#2563eb", "#d97706", "#7c3aed", "#dc2626", "#059669")[seq_along(r$sites)]
      plot(qx, tcs[, 1], type = "n", ylim = c(0, max(tcs) * 1.08),
           xlab = "Volume (Q)", ylab = "Total cost", main = "Total cost lines and crossover volumes")
      grid()
      for (i in seq_along(r$sites)) lines(qx, tcs[, i], col = cols[i], lwd = 2.5)
      for (q_pt in r$active_pts) {
        y_pt <- min(r$fc + r$vc * q_pt)
        abline(v = q_pt, lty = 2, col = "grey50")
        points(q_pt, y_pt, pch = 19, cex = 1.3, col = "#134e4a")
        text(q_pt, y_pt, labels = paste0("Q=", loc_num(q_pt, 1)), pos = 3, cex = 0.85, font = 2)
      }
      abline(v = r$Q, lty = 3, lwd = 2, col = "#f59e0b")
      points(r$Q, r$min_tc, pch = 18, cex = 2, col = "#f59e0b")
      legend("topleft", bty = "n", legend = c(r$sites, paste0("Q = ", loc_num(r$Q, 0))),
             col = c(cols, "#f59e0b"), lwd = c(rep(2.5, length(r$sites)), 2),
             lty = c(rep(1, length(r$sites)), 3))
    })

    output$be_eval_title <- renderText(paste0("Site costs at Q = ", loc_num(be_res()$Q, 2)))

    output$be_eval_table <- renderUI({
      ev <- be_res()$eval
      hdr <- tags$tr(lapply(names(ev), tags$th))
      rows <- lapply(seq_len(nrow(ev)), function(i) {
        tags$tr(class = if (nzchar(ev$Cheapest[i])) "loc-best-row" else NULL,
                tags$td(ev$Site[i]), tags$td(loc_num(ev$`Fixed cost`[i], 2)),
                tags$td(loc_num(ev$`Variable cost`[i], 2)),
                tags$td(loc_num(ev$`Total cost at Q`[i], 2)), tags$td(ev$Cheapest[i]))
      })
      div(class = "loc-grid-wrap", tags$table(class = "loc-out", tags$thead(hdr), tags$tbody(rows)))
    })

    output$be_ranges_table <- renderTable({
      rg <- be_res()$ranges
      data.frame(
        `Volume range` = ifelse(is.infinite(rg$`Volume to`),
                                paste0(loc_num(rg$`Volume from`, 2), " and above"),
                                paste0(loc_num(rg$`Volume from`, 2), " to ", loc_num(rg$`Volume to`, 2))),
        `Cheapest site` = rg$`Cheapest site`, check.names = FALSE
      )
    })

    output$be_cross_table <- renderTable({
      cr <- be_res()$crossovers
      if (nrow(cr) == 0) return(data.frame(Message = "No positive crossover volumes."))
      data.frame(Pair = cr$Pair, `Crossover Q` = loc_num(cr$`Crossover volume Q`, 2),
                 `Total cost` = loc_num(cr$`Total cost at Q`, 2),
                 `Lower envelope` = cr$`On lower envelope`, check.names = FALSE)
    })

    # ---------- Load-distance & centre of gravity ----------
    ld_rv <- reactiveValues(tick = 0L)
    observeEvent(input$ld_reset, {
      updateNumericInput(session, "ld_np", value = 5)
      updateNumericInput(session, "ld_nc", value = 3)
      ld_rv$tick <- ld_rv$tick + 1L
    })

    ld_np <- reactive(max(2L, min(12L, as.integer(req(input$ld_np)))))
    ld_nc <- reactive(max(1L, min(8L,  as.integer(req(input$ld_nc)))))

    output$ld_pts_ui <- renderUI({
      ld_rv$tick; n <- ld_np()
      lapply(seq_len(n), function(i) {
        kn <- isolate(input[[paste0("ld_pn", ld_rv$tick, "_", i)]]); kx <- isolate(input[[paste0("ld_px", ld_rv$tick, "_", i)]])
        ky <- isolate(input[[paste0("ld_py", ld_rv$tick, "_", i)]]); kw <- isolate(input[[paste0("ld_pw", ld_rv$tick, "_", i)]])
        fluidRow(
          column(3, textInput(ns(paste0("ld_pn", ld_rv$tick, "_", i)), if (i == 1) "Point" else NULL,
                              value = if (!is.null(kn)) kn else loc_sample_pts$name[i])),
          column(3, numericInput(ns(paste0("ld_px", ld_rv$tick, "_", i)), if (i == 1) "x" else NULL,
                                 value = if (!is.null(kx)) kx else loc_sample_pts$x[i])),
          column(3, numericInput(ns(paste0("ld_py", ld_rv$tick, "_", i)), if (i == 1) "y" else NULL,
                                 value = if (!is.null(ky)) ky else loc_sample_pts$y[i])),
          column(3, numericInput(ns(paste0("ld_pw", ld_rv$tick, "_", i)), if (i == 1) "Load" else NULL,
                                 value = if (!is.null(kw)) kw else loc_sample_pts$w[i], min = 0))
        )
      })
    })

    output$ld_cands_ui <- renderUI({
      ld_rv$tick; n <- ld_nc()
      lapply(seq_len(n), function(i) {
        kn <- isolate(input[[paste0("ld_cn", ld_rv$tick, "_", i)]]); kx <- isolate(input[[paste0("ld_cx", ld_rv$tick, "_", i)]])
        ky <- isolate(input[[paste0("ld_cy", ld_rv$tick, "_", i)]])
        fluidRow(
          column(4, textInput(ns(paste0("ld_cn", ld_rv$tick, "_", i)), if (i == 1) "Site" else NULL,
                              value = if (!is.null(kn)) kn else loc_sample_cands$name[i])),
          column(4, numericInput(ns(paste0("ld_cx", ld_rv$tick, "_", i)), if (i == 1) "x" else NULL,
                                 value = if (!is.null(kx)) kx else loc_sample_cands$x[i])),
          column(4, numericInput(ns(paste0("ld_cy", ld_rv$tick, "_", i)), if (i == 1) "y" else NULL,
                                 value = if (!is.null(ky)) ky else loc_sample_cands$y[i]))
        )
      })
    })

    ld_res <- reactive({
      np <- ld_np(); nc <- ld_nc()
      pts <- data.frame(
        name = make.unique(vapply(seq_len(np), function(i) {
          v <- input[[paste0("ld_pn", ld_rv$tick, "_", i)]]; if (is.null(v) || !nzchar(trimws(v))) loc_sample_pts$name[i] else trimws(v)
        }, character(1))),
        x = vapply(seq_len(np), function(i) { v <- input[[paste0("ld_px", ld_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_pts$x[i] else as.numeric(v) }, numeric(1)),
        y = vapply(seq_len(np), function(i) { v <- input[[paste0("ld_py", ld_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_pts$y[i] else as.numeric(v) }, numeric(1)),
        w = vapply(seq_len(np), function(i) { v <- input[[paste0("ld_pw", ld_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_pts$w[i] else as.numeric(v) }, numeric(1)),
        stringsAsFactors = FALSE
      )
      cands <- data.frame(
        name = make.unique(vapply(seq_len(nc), function(i) {
          v <- input[[paste0("ld_cn", ld_rv$tick, "_", i)]]; if (is.null(v) || !nzchar(trimws(v))) loc_sample_cands$name[i] else trimws(v)
        }, character(1))),
        x = vapply(seq_len(nc), function(i) { v <- input[[paste0("ld_cx", ld_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_cands$x[i] else as.numeric(v) }, numeric(1)),
        y = vapply(seq_len(nc), function(i) { v <- input[[paste0("ld_cy", ld_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_cands$y[i] else as.numeric(v) }, numeric(1)),
        stringsAsFactors = FALSE
      )
      validate(need(!anyNA(pts$x) && !anyNA(pts$y) && !anyNA(pts$w), "Fill in x, y and Load for every point."),
               need(all(pts$w >= 0) && sum(pts$w) > 0, "Loads must be non-negative and not all zero."),
               need(!anyNA(cands$x) && !anyNA(cands$y), "Fill in x and y for every candidate site."))
      loc_ld_calc(pts, cands, if (is.null(input$ld_metric)) "rectilinear" else input$ld_metric)
    })

    output$ld_note <- renderUI({
      r <- ld_res()
      best_c <- paste(r$ranking$Site[r$ranking$Rank == 1L], collapse = " / ")
      div(class = "loc-note",
          sprintf("Best candidate (%s): %s with load-distance score = %s. Centre of Gravity = (%s, %s) with score = %s.",
                  r$metric, best_c, loc_num(r$ranking$`Load-distance score`[1], 2),
                  loc_num(r$cog["x"], 3), loc_num(r$cog["y"], 3), loc_num(r$cog_score, 2)))
    })

    output$ld_plot <- renderPlot({
      r <- ld_res()
      all_x <- c(r$pts$x, r$cands$x, r$cog["x"]); all_y <- c(r$pts$y, r$cands$y, r$cog["y"])
      xr <- range(all_x); yr <- range(all_y)
      px <- max(diff(xr) * 0.18, 1); py <- max(diff(yr) * 0.18, 1)
      plot(r$pts$x, r$pts$y, type = "n",
           xlim = c(xr[1] - px, xr[2] + px), ylim = c(yr[1] - py, yr[2] + py),
           xlab = "x", ylab = "y", main = paste0("Existing points, candidates & Centre of Gravity (", r$metric, ")"))
      grid()
      cex_w <- 1.4 + 2.0 * (r$pts$w / max(r$pts$w))
      points(r$pts$x, r$pts$y, pch = 21, bg = "#cbd5e1", col = "#334155", cex = cex_w, lwd = 1.5)
      text(r$pts$x, r$pts$y, labels = paste0(r$pts$name, " (", loc_num(r$pts$w, 0), ")"), pos = 3, offset = 1.0, cex = 0.8)
      best_names <- r$ranking$Site[r$ranking$Rank == 1L]
      c_col <- ifelse(r$cands$name %in% best_names, "#0f766e", "#2563eb")
      points(r$cands$x, r$cands$y, pch = 15, col = c_col, cex = 1.8)
      text(r$cands$x, r$cands$y, labels = r$cands$name, pos = 1, cex = 0.85, font = 2, col = c_col)
      points(r$cog["x"], r$cog["y"], pch = 18, col = "#f59e0b", cex = 2.2)
      text(r$cog["x"], r$cog["y"], labels = "COG", pos = 3, cex = 0.9, font = 2, col = "#b45309")
      legend("topleft", bty = "n",
             legend = c("Existing point (size = load)", "Best candidate", "Other candidate", "Centre of Gravity"),
             pch = c(21, 15, 15, 18), pt.bg = c("#cbd5e1", NA, NA, NA),
             col = c("#334155", "#0f766e", "#2563eb", "#f59e0b"))
    })

    output$ld_rank_table <- renderUI({
      r <- ld_res(); rk <- r$ranking
      hdr <- tags$tr(tags$th("Rank"), tags$th("Site"), tags$th("x"), tags$th("y"),
                     tags$th(paste0("Load-distance (", r$metric, ")")))
      rows <- lapply(seq_len(nrow(rk)), function(i) {
        tags$tr(class = if (rk$Rank[i] == 1L) "loc-best-row" else NULL,
                tags$td(rk$Rank[i]), tags$td(rk$Site[i]), tags$td(loc_num(rk$x[i], 3)),
                tags$td(loc_num(rk$y[i], 3)), tags$td(loc_num(rk$`Load-distance score`[i], 2)))
      })
      cog_row <- tags$tr(class = "loc-tot-row", tags$td("-"), tags$td("Centre of Gravity"),
                         tags$td(loc_num(r$cog["x"], 3)), tags$td(loc_num(r$cog["y"], 3)),
                         tags$td(loc_num(r$cog_score, 2)))
      div(class = "loc-grid-wrap", tags$table(class = "loc-out", tags$thead(hdr), tags$tbody(rows, cog_row)))
    })

    output$ld_cog_table <- renderUI({
      r <- ld_res(); p <- r$pts; wx <- p$w * p$x; wy <- p$w * p$y
      hdr <- tags$tr(tags$th("Point"), tags$th("x"), tags$th("y"), tags$th("Load (w)"),
                     tags$th("w * x"), tags$th("w * y"))
      rows <- lapply(seq_len(nrow(p)), function(i) {
        tags$tr(tags$td(p$name[i]), tags$td(loc_num(p$x[i], 3)), tags$td(loc_num(p$y[i], 3)),
                tags$td(loc_num(p$w[i], 2)), tags$td(loc_num(wx[i], 2)), tags$td(loc_num(wy[i], 2)))
      })
      tot <- tags$tr(class = "loc-tot-row", tags$td("Total / COG"),
                     tags$td(paste0("x* = ", loc_num(r$cog["x"], 4))),
                     tags$td(paste0("y* = ", loc_num(r$cog["y"], 4))),
                     tags$td(loc_num(sum(p$w), 2)), tags$td(loc_num(sum(wx), 2)), tags$td(loc_num(sum(wy), 2)))
      div(class = "loc-grid-wrap", tags$table(class = "loc-out", tags$thead(hdr), tags$tbody(rows, tot)))
    })

    # ---------- Single new facility ----------
    sf_rv <- reactiveValues(tick = 0L)
    observeEvent(input$sf_reset, {
      updateNumericInput(session, "sf_np", value = 5)
      updateNumericInput(session, "sf_tol", value = 0.0001)
      updateNumericInput(session, "sf_maxit", value = 100)
      sf_rv$tick <- sf_rv$tick + 1L
    })

    sf_np <- reactive(max(2L, min(12L, as.integer(req(input$sf_np)))))

    output$sf_pts_ui <- renderUI({
      sf_rv$tick; n <- sf_np()
      lapply(seq_len(n), function(i) {
        kn <- isolate(input[[paste0("sf_pn", sf_rv$tick, "_", i)]]); kx <- isolate(input[[paste0("sf_px", sf_rv$tick, "_", i)]])
        ky <- isolate(input[[paste0("sf_py", sf_rv$tick, "_", i)]]); kw <- isolate(input[[paste0("sf_pw", sf_rv$tick, "_", i)]])
        fluidRow(
          column(3, textInput(ns(paste0("sf_pn", sf_rv$tick, "_", i)), if (i == 1) "Point" else NULL,
                              value = if (!is.null(kn)) kn else loc_sample_pts$name[i])),
          column(3, numericInput(ns(paste0("sf_px", sf_rv$tick, "_", i)), if (i == 1) "x" else NULL,
                                 value = if (!is.null(kx)) kx else loc_sample_pts$x[i])),
          column(3, numericInput(ns(paste0("sf_py", sf_rv$tick, "_", i)), if (i == 1) "y" else NULL,
                                 value = if (!is.null(ky)) ky else loc_sample_pts$y[i])),
          column(3, numericInput(ns(paste0("sf_pw", sf_rv$tick, "_", i)), if (i == 1) "Weight" else NULL,
                                 value = if (!is.null(kw)) kw else loc_sample_pts$w[i], min = 0))
        )
      })
    })

    sf_res <- reactive({
      n <- sf_np()
      pts <- data.frame(
        name = make.unique(vapply(seq_len(n), function(i) {
          v <- input[[paste0("sf_pn", sf_rv$tick, "_", i)]]; if (is.null(v) || !nzchar(trimws(v))) loc_sample_pts$name[i] else trimws(v)
        }, character(1))),
        x = vapply(seq_len(n), function(i) { v <- input[[paste0("sf_px", sf_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_pts$x[i] else as.numeric(v) }, numeric(1)),
        y = vapply(seq_len(n), function(i) { v <- input[[paste0("sf_py", sf_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_pts$y[i] else as.numeric(v) }, numeric(1)),
        w = vapply(seq_len(n), function(i) { v <- input[[paste0("sf_pw", sf_rv$tick, "_", i)]]; if (is.null(v)) loc_sample_pts$w[i] else as.numeric(v) }, numeric(1)),
        stringsAsFactors = FALSE
      )
      validate(need(!anyNA(pts$x) && !anyNA(pts$y) && !anyNA(pts$w), "Fill in x, y and Weight for every point."),
               need(all(pts$w >= 0) && sum(pts$w) > 0, "Weights must be non-negative and not all zero."))
      tol <- if (is.null(input$sf_tol) || is.na(input$sf_tol) || input$sf_tol <= 0) 1e-4 else input$sf_tol
      maxit <- if (is.null(input$sf_maxit) || is.na(input$sf_maxit)) 100L else max(5L, min(500L, as.integer(input$sf_maxit)))
      mx <- loc_weighted_median(pts$name, pts$x, pts$w)
      my <- loc_weighted_median(pts$name, pts$y, pts$w)
      rect_cost <- sum(pts$w * (abs(mx$opt - pts$x) + abs(my$opt - pts$y)))
      euc <- loc_weiszfeld_solve(pts, tol = tol, max_iter = maxit)
      list(pts = pts, mx = mx, my = my, rect_cost = rect_cost, euc = euc)
    })

    output$sf_note <- renderUI({
      r <- sf_res()
      rx <- if (r$mx$exact_tie) paste0("[", loc_num(r$mx$opt, 3), ", ", loc_num(r$mx$opt_hi, 3), "]") else loc_num(r$mx$opt, 3)
      ry <- if (r$my$exact_tie) paste0("[", loc_num(r$my$opt, 3), ", ", loc_num(r$my$opt_hi, 3), "]") else loc_num(r$my$opt, 3)
      div(class = "loc-note",
          sprintf("Rectilinear median (W/2 = %s): (x*, y*) = (%s, %s), cost = %s. Euclidean Weiszfeld (%s): (x*, y*) = (%s, %s), cost = %s.",
                  loc_num(r$mx$half_weight, 2), rx, ry, loc_num(r$rect_cost, 2),
                  r$euc$stop_note, loc_num(r$euc$x, 4), loc_num(r$euc$y, 4), loc_num(r$euc$cost, 2)))
    })

    output$sf_map_plot <- renderPlot({
      r <- sf_res(); p <- r$pts; it <- r$euc$iterations
      all_x <- c(p$x, r$mx$opt, r$euc$x, r$euc$cog["x"]); all_y <- c(p$y, r$my$opt, r$euc$y, r$euc$cog["y"])
      xr <- range(all_x); yr <- range(all_y)
      px <- max(diff(xr) * 0.18, 1); py <- max(diff(yr) * 0.18, 1)
      plot(p$x, p$y, type = "n",
           xlim = c(xr[1] - px, xr[2] + px), ylim = c(yr[1] - py, yr[2] + py),
           xlab = "x", ylab = "y", main = "Rectilinear median vs. Euclidean Weiszfeld")
      grid()
      cex_w <- 1.4 + 2.0 * (p$w / max(p$w))
      points(p$x, p$y, pch = 21, bg = "#cbd5e1", col = "#334155", cex = cex_w, lwd = 1.5)
      text(p$x, p$y, labels = paste0(p$name, " (", loc_num(p$w, 0), ")"), pos = 3, offset = 1.0, cex = 0.8)
      lines(it$x, it$y, col = "#2563eb", lwd = 2, lty = 2)
      points(r$euc$cog["x"], r$euc$cog["y"], pch = 18, col = "#f59e0b", cex = 2.0)
      points(r$mx$opt, r$my$opt, pch = 15, col = "#0f766e", cex = 2.0)
      points(r$euc$x, r$euc$y, pch = 17, col = "#2563eb", cex = 2.0)
      legend("topleft", bty = "n",
             legend = c("Existing point (size = weight)", "Rectilinear median", "COG (Weiszfeld start)", "Euclidean Weiszfeld"),
             pch = c(21, 15, 18, 17), pt.bg = c("#cbd5e1", NA, NA, NA),
             col = c("#334155", "#0f766e", "#f59e0b", "#2563eb"))
    })

    render_med_html <- function(med, axis_label) {
      tab <- med$table
      hdr <- tags$tr(tags$th("Point"), tags$th(axis_label), tags$th("Weight"),
                     tags$th("Cum. weight"), tags$th("Status"))
      rows <- lapply(seq_len(nrow(tab)), function(i) {
        tags$tr(class = if (i %in% med$med_idx) "loc-med-row" else NULL,
                tags$td(tab$Point[i]), tags$td(loc_num(tab$Coordinate[i], 3)),
                tags$td(loc_num(tab$Weight[i], 2)), tags$td(loc_num(tab$`Cumulative weight`[i], 2)),
                tags$td(tab$Status[i]))
      })
      div(class = "loc-grid-wrap", tags$table(class = "loc-out", tags$thead(hdr), tags$tbody(rows)))
    }

    output$sf_med_x_table <- renderUI(render_med_html(sf_res()$mx, "x (sorted)"))
    output$sf_med_y_table <- renderUI(render_med_html(sf_res()$my, "y (sorted)"))

    output$sf_iter_table <- renderTable({
      it <- sf_res()$euc$iterations
      data.frame(Iteration = it$Iteration, x = loc_num(it$x, 5), y = loc_num(it$y, 5),
                 `Euclidean cost` = loc_num(it$`Euclidean cost`, 4),
                 `Step size` = ifelse(is.na(it$`Step size`), "", loc_num(it$`Step size`, 6)),
                 Note = it$Note, check.names = FALSE)
    })
  })
}
