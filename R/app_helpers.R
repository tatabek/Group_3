# ============================================================
# APP HELPERS (look, Run button, explanations - shared by every module)
# File location: R/app_helpers.R
#
# CONTENTS
#   1. Theme             app_theme(): colours, cards, tooltips (used once, in app.R)
#   2. Input helpers     lab(): label with a "?" explanation, step_h(): numbered section title
#   3. Guide cards       guide(): what a tab is for, what it needs and what the symbols mean
#   4. Run button        run_ui(), result_panel() and run_server(): nothing is calculated before
#                        the user presses Run, and the user is told when the inputs have changed
#   5. Result helpers    answer(), kpis()
#   6. Start page        home_ui()
# ============================================================
library(shiny)


# ############################################################
# 1. THEME
# ############################################################

app_theme <- function() {
  tagList(
    tags$style(HTML("
      body{background:#f6f8f8;color:#1f2937;}
      .navbar-default{background-color:#0f766e;border-color:#0f766e;}
      .navbar-default .navbar-brand{color:#fff;font-weight:700;}
      .navbar-default .navbar-nav>li>a{color:#d1fae5;}
      .navbar-default .navbar-nav>li>a:hover{color:#fff;}
      .navbar-default .navbar-nav>.active>a,.navbar-default .navbar-nav>.active>a:hover,
      .navbar-default .navbar-nav>.active>a:focus,
      .navbar-default .navbar-nav>.open>a,.navbar-default .navbar-nav>.open>a:hover,
      .navbar-default .navbar-nav>.open>a:focus{background-color:#115e59;color:#fff;border-bottom:3px solid #f59e0b;}
      .navbar-default .navbar-nav .dropdown-menu>.active>a,
      .navbar-default .navbar-nav .dropdown-menu>.active>a:hover{background-color:#0f766e;color:#fff;}
      .nav-tabs>li.active>a,.nav-tabs>li.active>a:focus,.nav-tabs>li.active>a:hover{color:#0f766e;font-weight:600;}
      .well{background:#fff;border:1px solid #dbe5e4;border-radius:12px;box-shadow:0 1px 3px rgba(15,23,42,.06);}
      .tab-content>.tab-pane>.row{margin-top:14px;}

      /* numbered section titles in the input panel */
      .step{display:flex;align-items:center;gap:9px;margin:18px 0 10px 0;font-weight:700;color:#134e4a;font-size:15px;}
      .step:first-child{margin-top:0;}
      .step .num{flex:none;width:24px;height:24px;border-radius:50%;background:#0f766e;color:#fff;font-size:13px;
                 display:inline-flex;align-items:center;justify-content:center;}

      /* labels with a ? */
      .control-label,.well label,.tip-wrap{position:relative;}
      .hint{display:inline-flex;align-items:center;justify-content:center;width:16px;height:16px;margin-left:6px;
            border-radius:50%;background:#ccfbf1;color:#0f766e;font-size:11px;font-weight:700;cursor:help;vertical-align:1px;}
      .hint:hover,.hint:focus{background:#0f766e;color:#fff;outline:none;}
      .hint::after{content:attr(data-tip);display:none;pointer-events:none;position:absolute;left:0;top:calc(100% + 4px);z-index:2000;
                   width:270px;background:#134e4a;color:#fff;font-size:12.5px;font-weight:400;line-height:1.45;text-align:left;
                   white-space:normal;padding:9px 12px;border-radius:8px;box-shadow:0 6px 18px rgba(15,23,42,.25);}
      .hint:hover::after,.hint:focus::after{display:block;}

      /* Run button: stays visible while the input panel is scrolled */
      .run-box{position:sticky;bottom:0;z-index:20;background:#fff;padding:12px 0 6px 0;margin-top:14px;border-top:1px solid #e2e8f0;}
      .btn-run,.btn-run:active,.btn-run:active:hover{background:#0f766e;color:#fff;border:none;font-weight:700;font-size:16px;padding:10px;border-radius:9px;}
      .btn-run:hover,.btn-run:focus{background:#115e59;color:#fff;}
      .shiny-busy .btn-run{opacity:.65;cursor:progress;}
      .stale{background:#fffbeb;border:1px solid #fcd34d;border-left:5px solid #f59e0b;color:#78350f;
             padding:9px 14px;border-radius:8px;margin-bottom:14px;}
      .problem{background:#fff7ed;border:1px solid #fdba74;border-left:5px solid #ea580c;color:#7c2d12;
               padding:12px 16px;border-radius:8px;margin-bottom:14px;}
      .problem ul{margin:4px 0 0 0;padding-left:20px;}

      /* guide card */
      .guide{background:#fff;border:1px solid #dbe5e4;border-radius:12px;padding:20px 22px;margin-bottom:16px;
             box-shadow:0 1px 3px rgba(15,23,42,.06);}
      .guide .q{font-size:20px;font-weight:700;color:#134e4a;margin:0 0 6px 0;}
      .guide .when{color:#475569;margin-bottom:14px;max-width:760px;}
      .guide .sec{font-size:12px;text-transform:uppercase;letter-spacing:.6px;color:#64748b;font-weight:700;margin:14px 0 8px 0;}
      .guide ol{padding-left:20px;margin:0;} .guide ol li{margin-bottom:3px;}
      .symbols{display:grid;grid-template-columns:repeat(auto-fill,minmax(235px,1fr));gap:9px;}
      .symbols .s{display:flex;gap:11px;align-items:flex-start;background:#f0fdfa;border-radius:9px;padding:9px 11px;}
      .symbols .b{flex:none;min-width:38px;height:34px;padding:0 7px;border-radius:7px;background:#0f766e;color:#fff;font-weight:700;
                  display:flex;align-items:center;justify-content:center;font-family:Georgia,'Times New Roman',serif;font-size:16px;}
      .symbols .n{font-weight:700;color:#134e4a;line-height:1.25;} .symbols .d{font-size:12.5px;color:#475569;line-height:1.4;}
      .ready{background:#0f766e;color:#fff;border-radius:10px;padding:12px 18px;font-weight:600;margin-bottom:16px;}
      details.guide-again{margin:22px 0;} details.guide-again>summary{cursor:pointer;color:#0f766e;font-weight:700;margin-bottom:10px;display:list-item;}

      /* results */
      .answer{background:#ecfdf5;border-left:6px solid #0f766e;padding:14px 18px;margin:0 0 14px 0;border-radius:8px;
              color:#134e4a;font-size:17px;font-weight:600;line-height:1.45;}
      .answer .more{font-size:14px;font-weight:400;margin-top:4px;}
      .kpi{display:inline-block;min-width:140px;margin:0 10px 12px 0;padding:10px 16px;border-radius:10px;vertical-align:top;
           background:#fff;border:1px solid #d9e6e4;border-left:5px solid #14b8a6;}
      .kpi .lab{font-size:12px;color:#5b6b6a;} .kpi .val{font-size:24px;font-weight:700;color:#134e4a;}
      .kpi.best{background:#0f766e;border-color:#0f766e;border-left-color:#f59e0b;}
      .kpi.best .lab{color:#ccfbf1;} .kpi.best .val{color:#fff;}
      .shiny-table{background:#fff;}
      .shiny-output-error-validation{color:#9a3412;}

      /* start page */
      .hero{background:linear-gradient(120deg,#0f766e,#14b8a6);color:#fff;border-radius:16px;padding:30px 34px;margin:14px 0 20px 0;}
      .hero h1{margin:0 0 6px 0;font-weight:800;font-size:32px;} .hero p{font-size:16px;margin:0;opacity:.95;max-width:720px;}
      .cards{display:grid;grid-template-columns:repeat(auto-fit,minmax(235px,1fr));gap:16px;}
      .card-q{background:#fff;border:1px solid #dbe5e4;border-top:5px solid #14b8a6;border-radius:12px;padding:18px 20px;
              box-shadow:0 1px 3px rgba(15,23,42,.06);}
      .card-q h3{margin:0 0 2px 0;font-size:19px;font-weight:700;color:#134e4a;} .card-q .m{color:#64748b;font-size:13px;margin-bottom:10px;}
      .card-q a.go{display:block;padding:7px 0;border-top:1px solid #eef2f2;color:#1f2937;text-decoration:none;cursor:pointer;}
      .card-q a.go b{color:#0f766e;} .card-q a.go:hover b{text-decoration:underline;}
      .flow{display:flex;flex-wrap:wrap;gap:10px;margin:0 0 20px 0;padding:0;list-style:none;}
      .flow li{background:#fff;border:1px solid #dbe5e4;border-radius:999px;padding:7px 16px;} .flow b{color:#0f766e;margin-right:6px;}
    ")),
    tags$script(HTML("
      // a click on the ? only shows the explanation, it does not change the input
      document.addEventListener('click', function(e){
        if (e.target.classList && e.target.classList.contains('hint')) { e.preventDefault(); e.target.focus(); }
        // links of the start page: open the tabs named in data-go, one after the other
        var a = e.target.closest && e.target.closest('a.go');
        if (a) {
          e.preventDefault();
          a.dataset.go.split('|').forEach(function(name){
            // visible tabs first; tabs inside a result area that is still hidden (before Run) also count
            var all = Array.prototype.filter.call(document.querySelectorAll('a[data-value]'), function(t){
              return t.dataset.value === name; });
            var seen = all.filter(function(t){ return t.offsetParent !== null || t.closest('.dropdown-menu'); });
            var tab = seen[0] || all[0];
            if (tab) tab.click();
          });
          window.scrollTo(0, 0);
        }
      });
    "))
  )
}


# ############################################################
# 2. INPUT HELPERS
# ############################################################

# Label with a "?" that explains the input when the mouse is on it (or when it is tapped)
lab <- function(text, help = NULL) {
  if (is.null(help)) return(text)
  tagList(text, tags$span(class = "hint", tabindex = "0", role = "note", `aria-label` = help, `data-tip` = help, "?"))
}

# The same for headings that are not input labels
lab_h <- function(text, help) span(class = "tip-wrap", lab(text, help))

# Numbered section title in the input panel
step_h <- function(n, title) div(class = "step", span(class = "num", n), title)

# Error measures the user can choose from
criteria_choices <- c("MSE (large misses count more)" = "MSE",
                      "MAPE (average miss in %)" = "MAPE",
                      "MAD (average miss in units)" = "MAD")


# ############################################################
# 3. GUIDE CARDS
# ############################################################

# question: the planning question the tab answers; when: when to use it; steps: what to do;
# symbols: list(c(symbol, name, explanation), ...)
guide <- function(question, when, steps = NULL, symbols = NULL) {
  div(class = "guide",
      p(class = "q", question),
      div(class = "when", when),
      if (!is.null(steps)) tagList(div(class = "sec", "How to use it"), tags$ol(lapply(steps, tags$li))),
      if (!is.null(symbols)) tagList(
        div(class = "sec", "Symbols and terms"),
        div(class = "symbols", lapply(symbols, function(s)
          div(class = "s", span(class = "b", s[1]), div(div(class = "n", s[2]), div(class = "d", s[3])))))))
}


# Lower case for comparing column and file names. tolower() and ignore.case follow the language of the
# server: with Turkish settings "I" becomes a dotless i, so "Interest" would not match "interest".
to_lower <- function(x) {
  x <- gsub("\u0130|\u0131", "i", x)
  chartr("ABCDEFGHIJKLMNOPQRSTUVWXYZ", "abcdefghijklmnopqrstuvwxyz", x)
}


# ############################################################
# 4. RUN BUTTON
# ############################################################

run_ui <- function(ns, label = "Run", id = "run") {
  div(class = "run-box", actionButton(ns(id), paste("\u25b6", label), class = "btn-run", width = "100%"))
}

# Results of one calculation: a message when the inputs have a problem, otherwise the results
guard_ui <- function(ns, id, ...) {
  tagList(uiOutput(ns(paste0(id, "_problem"))),
          conditionalPanel(sprintf("output['%s']", ns(paste0(id, "_ok"))), ...))
}

# res: reactive with the results. Its validate() messages are shown once, above the results.
guard_server <- function(output, id, res) {
  state <- reactive(tryCatch({ res(); NULL }, error = function(e) e))
  output[[paste0(id, "_ok")]] <- reactive(is.null(state()))
  outputOptions(output, paste0(id, "_ok"), suspendWhenHidden = FALSE)
  output[[paste0(id, "_problem")]] <- renderUI({
    e <- state()
    if (is.null(e)) return(NULL)
    msg <- conditionMessage(e)
    if (!inherits(e, "shiny.silent.error")) msg <- paste("The calculation could not be completed:", msg)
    if (!nzchar(msg)) msg <- "An input is empty. Please fill in every field and press Run again."
    div(class = "problem", strong("Please check the inputs"),
        tags$ul(lapply(strsplit(msg, "\n", fixed = TRUE)[[1]], tags$li)))
  })
}

# Before the first Run: the guide. After Run: the results, and the guide in a closed box below them.
result_panel <- function(ns, guide, ..., id = "run") {
  pressed <- sprintf("input['%s'] > 0", ns(id))
  tagList(
    conditionalPanel(sprintf("!(%s)", pressed),
                     div(class = "ready", "Check the inputs, then press \u25b6 Run to see the results. The sample data is already filled in."),
                     guide),
    conditionalPanel(pressed, uiOutput(ns(paste0(id, "_stale"))), guard_ui(ns, id, ...),
                     tags$details(class = "guide-again", tags$summary("Guide: what this tab does and what the symbols mean"), guide)))
}

# Call inside moduleServer(). res: eventReactive(input$<id>, ...) with everything the results need.
# inputs: regular expression for the names of the inputs that belong to this Run button;
# extra: reactive with other values the results depend on (for example data shared by several tabs)
run_server <- function(input, output, res, id = "run", inputs = ".", extra = reactive(NULL)) {
  guard_server(output, id, res)
  values <- reactive({
    v <- reactiveValuesToList(input)
    v <- v[grepl(inputs, names(v), perl = TRUE) & !grepl("(^|[_-])run$", names(v))]
    list(v[order(names(v))], extra())
  })
  last <- reactiveVal(NULL)
  observeEvent(input[[id]], last(values()))
  # On a slow connection some fields arrive after Run was pressed. They still hold their default values,
  # which the calculation used, so their arrival is not a change. (An uploaded file is one.)
  observeEvent(values(), {
    req(!is.null(last()))
    seen <- last(); now <- values()
    late <- grep("file", setdiff(names(now[[1]]), names(seen[[1]])), value = TRUE, invert = TRUE)
    req(length(late) > 0)
    v <- c(seen[[1]], now[[1]][late])
    last(list(v[order(names(v))], seen[[2]]))
  }, priority = 10)
  output[[paste0(id, "_stale")]] <- renderUI({
    req(!is.null(last()))
    if (identical(last(), values())) return(NULL)
    div(class = "stale", strong("The inputs have changed."), " The results below belong to the previous inputs. Press \u25b6 Run to update them.")
  })
}


# ############################################################
# 5. RESULT HELPERS
# ############################################################

# The result in one sentence, with an optional second line
answer <- function(text, more = NULL) div(class = "answer", text, if (!is.null(more)) div(class = "more", more))

# Cards with the most important numbers: kpis(c("Order quantity" = "97 units", ...)); the first one is highlighted
kpis <- function(x) {
  tagList(lapply(seq_along(x), function(i)
    div(class = paste("kpi", if (i == 1) "best"), div(class = "lab", names(x)[i]), div(class = "val", x[[i]]))))
}


# ############################################################
# 6. START PAGE
# ############################################################

home_ui <- function() {
  go <- function(path, name, text) tags$a(class = "go", href = "#", `data-go` = path, tags$b(name), " \u2013 ", text)
  card <- function(title, module, ...) div(class = "card-q", h3(title), div(class = "m", module), ...)
  tagList(
    div(class = "hero", h1("What do you need to decide?"),
        p("Pick a question. Every tool comes with sample data, explains its inputs and gives the result as a plain sentence, a table and a chart.")),
    tags$ul(class = "flow",
            tags$li(tags$b("1"), "Choose a tool"), tags$li(tags$b("2"), "Enter or upload your data"),
            tags$li(tags$b("3"), "Press Run"), tags$li(tags$b("4"), "Read the recommendation")),
    div(class = "cards",
        card("How much will we sell?", "Forecasting",
             go("Forecasting|Stationary Series", "Demand is stable", "moving averages, exponential smoothing, seasonal factors"),
             go("Forecasting|Trend Series", "Demand grows or falls", "Holt's method"),
             go("Forecasting|Seasonal Series", "Demand repeats every year or week", "seasonal decomposition, Winters' method"),
             go("Forecasting|Box-Jenkins", "A statistical model is needed", "AR, MA, ARMA, ARIMA")),
        card("How many workers do we need?", "Aggregate Planning",
             go("Aggregate Planning|Heuristic plans", "Quick plans", "follow the demand, keep the workforce constant, or mix"),
             go("Aggregate Planning|Linear programming", "Cheapest plan", "with overtime, idle time and subcontracting"),
             go("Aggregate Planning|Transportation method", "Fixed workforce", "where to use overtime and subcontracting"),
             go("Aggregate Planning|Disaggregation", "Split the plan", "production of each product family")),
        card("How much and when should we order?", "Inventory Planning",
             go("Inventory Planning|ABC analysis", "Which items matter most?", "ABC analysis"),
             go("Inventory Planning|EOQ and reorder point", "Regular orders", "order quantity and reorder point"),
             go("Inventory Planning|Production lot size (EPQ)", "We make it ourselves", "production lot size"),
             go("Inventory Planning|All-units quantity discount", "The supplier gives discounts", "best order quantity"),
             go("Inventory Planning|Single period (Newsvendor)", "One chance to order", "seasonal or perishable items")),
        card("How should the plant be arranged?", "Facility Layout",
             go("Facility Layout|From-to chart", "Where is handling cost high?", "from-to chart"),
             go("Facility Layout|Assignment model (Hungarian)", "Which machine goes where?", "assignment model"),
             go("Facility Layout|Pairwise exchange (CRAFT)", "Which departments should swap?", "CRAFT")),
        card("Where should we locate?", "Facility Location",
             go("Facility Location|Weighted factor rating", "Compare sites with scores", "weighted factor rating"),
             go("Facility Location|Break-even analysis", "Which site is cheapest at our volume?", "break-even analysis"),
             go("Facility Location|Load-distance & centre of gravity", "Which site is closest to the loads?", "load-distance"),
             go("Facility Location|Single new facility", "Best point on the map", "weighted median and Weiszfeld")))
  )
}
