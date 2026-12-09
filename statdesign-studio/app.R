# StatDesign Studio: a no-code app for the KFUPM Experimental Design course.

library(shiny)
library(bslib)

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = TRUE)

# A folder that mixes files from different versions fails later with a cryptic "could not find function".
# Check the files that must go together and say which one is out of date.
local({
  need <- c(ps_is_fact = "R/problem_blocks.R", ps_run_block = "R/problem_blocks.R", ps_run_fact = "R/problem_factorial.R",
            ps_fact_posthoc = "R/problem_factorial.R", ps_type_of = "R/problem_engine.R", ps_classify = "R/problem_engine.R",
            problems_ui = "R/mod_problems.R", team_ui = "R/mod_team.R")
  here <- environment()   # the app's functions are loaded into the app's environment, not the global one
  miss <- names(need)[!vapply(names(need), function(n) exists(n, envir = here), TRUE)]
  if (length(miss)) stop(sprintf("Your copy of StatDesign Studio mixes old and new files: %s is missing. Replace the whole folder (keep your ai_key.txt) with the latest version, in particular %s.",
                                 paste0(miss, "()", collapse = ", "), paste(unique(need[miss]), collapse = ", ")), call. = FALSE)
  if (!file.exists("www/share.js") || !file.exists("www/tour.js")) stop("www/share.js or www/tour.js is missing: copy the whole www folder from the latest version.", call. = FALSE)
})

# Private settings such as the built-in AI key live in .Renviron next to this file (never committed).
local({
  f <- riaz_load_env(".")
  b <- riaz_builtin()
  message(if (!is.null(b)) sprintf("Ask Professor Riaz: built-in key loaded from %s (%s, model %s). Students need no key.", basename(f %||% "the environment"), AI_PROVIDERS[[b$provider]]$name, b$model)
          else if (is.null(f)) sprintf("Ask Professor Riaz: no built-in key. To add one, put a file named ai_key.txt holding the key in %s and restart.", normalizePath("."))
          else sprintf("Ask Professor Riaz: %s was found but RIAZ_API_KEY is empty or still the placeholder, so students must enter their own key.", basename(f)))
})

options(shiny.maxRequestSize = 50 * 1024^2)

# Classify every problem once at start-up (problem type, test, post-hoc) so the Problem Sets
# categories and filters open instantly.
invisible(lapply(PROBLEMS, ps_classify))

PAGES <- c("home", "advisor", "data", "desc", "one", "two", "k", "problems", "cases", "papers", "crd", "rcbd", "lsd", "glsd", "fact", "twok", "confounded", "frac", "split", "planner", "report", "learn", "team")

JUMP_CHOICES <- c(
  "Home" = "home", "Test Advisor" = "advisor", "Data Studio: upload a file" = "data",
  "Descriptive statistics" = "desc", "One sample tests" = "one", "Two sample tests (t-test, Mann-Whitney)" = "two",
  "k samples (one-way ANOVA, Kruskal-Wallis)" = "k",
  "Problem Sets: Chapter 2 to 9 exercises, custom problems" = "problems",
  "Case Lab: practical ISE and Statistics cases, with XP and ranks" = "cases",
  "Paper Replications: published papers re-created with the app" = "papers",
  "CRD: Completely Randomized Design" = "crd", "RCBD: Randomized Complete Block Design" = "rcbd",
  "Latin Square Design" = "lsd", "Graeco-Latin Square Design" = "glsd", "Factorial designs: two- and three-factor, interactions" = "fact",
  "2^k Factorial: two-level designs with two to five factors" = "twok",
  "Confounded 2^k: blocks, confounded and partially confounded effects" = "confounded",
  "Fractional Factorial: 2^(k-p) designs, aliases, resolution" = "frac",
  "Split-Plot: whole-plot and subplot factors, two errors" = "split",
  "Design Planner: randomised layouts" = "planner", "Report builder" = "report", "Learn: method guides" = "learn",
  "About the team (Group 4), aim and objectives" = "team")

ui <- page(
  theme = bs_theme(version = 5, primary = "#008540", secondary = "#003E51", success = "#008540",
                   warning = "#AA8A00", danger = "#A42A1F", info = "#003E51",
                   base_font = font_collection("Poppins", "system-ui", "sans-serif"),
                   code_font = font_collection("Roboto Mono", "ui-monospace", "monospace"),
                   "border-radius" = "10px"),
  title = "StatDesign Studio",
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&family=Poppins:wght@400;500;600;700&family=Roboto+Mono:wght@400;500&family=Cairo:wght@400;500;600;700&display=swap"),
    tags$link(rel = "stylesheet", href = "app.css"),
    tags$link(rel = "stylesheet", href = "design.css"),
    tags$link(rel = "stylesheet", href = "papers.css"),
    tags$link(rel = "stylesheet", href = "cases.css"),
    tags$link(rel = "icon", href = "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 24 24'%3E%3Crect width='24' height='24' rx='6' fill='%23DAC961'/%3E%3Cpath d='M12 18V10M17 18V6M7 18v-4' stroke='%2300573F' stroke-width='2.4' stroke-linecap='round'/%3E%3C/svg%3E"),
    tags$link(rel = "stylesheet", href = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.css"),
    tags$script(src = "https://cdn.jsdelivr.net/npm/katex@0.16.11/dist/katex.min.js", defer = NA),
    tags$script(HTML(sprintf("window.SDS_I18N = %s;", i18n_json()))),
    tags$script(src = "app.js"),
    tags$script(src = "i18n.js"),
    tags$script(src = "share.js"),
    tags$script(src = "tour.js"),
    tags$script(src = "paper_reader.js"),
    tags$script(src = "cases.js")
  ),
  tags$a(class = "skip-link", href = "#main-content", "Skip to the content"),
  div(class = "app",
      sidebar_ui(),
      div(class = "main", role = "main",
          topbar_ui(),
          div(class = "content", id = "main-content", tabindex = "-1",
              uiOutput("paper_back"),
              uiOutput("case_back"),
              tabsetPanel(
                id = "pages", type = "hidden",
                tabPanelBody("home", home_ui()),
                tabPanelBody("advisor", advisor_ui("advisor")),
                tabPanelBody("data", data_studio_ui("data")),
                tabPanelBody("desc", desc_ui("desc")),
                tabPanelBody("one", problems_ui("one", "one")),
                tabPanelBody("two", problems_ui("two", "two")),
                tabPanelBody("k", problems_ui("k", "k")),
                tabPanelBody("problems", problems_ui("problems")),
                tabPanelBody("cases", cases_ui("cases")),
                tabPanelBody("papers", papers_ui("papers")),
                tabPanelBody("crd", problems_ui("crd", "crd")),
                tabPanelBody("rcbd", problems_ui("rcbd", "rcbd")),
                tabPanelBody("lsd", problems_ui("lsd", "lsd")),
                tabPanelBody("glsd", problems_ui("glsd", "glsd")),
                tabPanelBody("fact", problems_ui("fact", "fact")),
                tabPanelBody("twok", problems_ui("twok", "twok")),
                tabPanelBody("confounded", problems_ui("confounded", "confounded")),
                tabPanelBody("frac", problems_ui("frac", "frac")),
                tabPanelBody("split", problems_ui("split", "split")),
                tabPanelBody("planner", planner_ui("planner")),
                tabPanelBody("report", report_ui("report")),
                tabPanelBody("learn", learn_ui("learn")),
                tabPanelBody("team", team_ui())
              ))),
      riaz_ui("riaz"))
)

server <- function(input, output, session) {
  store <- reactiveValues(datasets = list(), active = NULL, grid_rev = 0, ds_tab = NULL, pins = list(), report_src = list(), pin_seq = 0)
  goto <- reactiveVal(NULL)

  # ---------- Navigation ----------
  show_page <- function(page) {
    if (!page %in% PAGES) return()
    if (page %in% LAZY_PAGES) srv_get(page)
    updateTabsetPanel(session, "pages", selected = page)
    session$sendCustomMessage("nav", list(page = page, crumb = PAGE_CRUMB[[page]]))
  }
  observeEvent(input$nav, show_page(input$nav))
  updateSelectizeInput(session, "jump", choices = JUMP_CHOICES, selected = "", server = FALSE)
  observeEvent(input$jump, { if (nzchar(input$jump)) { show_page(input$jump); updateSelectizeInput(session, "jump", selected = "") } })

  open_project <- function(path) {
    p <- tryCatch(jsonlite::fromJSON(path, simplifyVector = FALSE), error = function(e) NULL)
    if (is.null(p) || !identical(p$app, "StatDesign Studio") || is.null(p$datasets)) {
      showNotification("That file is not a StatDesign Studio project.", type = "error"); return()
    }
    n <- 0; last <- NULL
    for (d in p$datasets) {
      cols <- unlist(d$columns)
      df <- as.data.frame(setNames(lapply(d$data, json_chr), cols), stringsAsFactors = FALSE, check.names = FALSE)
      ds <- list(id = d$id, name = d$name, data = df, types = setNames(unlist(d$types), cols),
                 source = d$source %||% "Project", sheet = d$sheet, file = d$file,
                 notes = unlist(d$notes) %||% character(0), ignored = unlist(d$ignored), created = Sys.time())
      store$datasets[[ds$id]] <- ds; n <- n + 1; last <- ds$id
    }
    if (n) { store$active <- last; store$grid_rev <- store$grid_rev + 1 }
    showNotification(sprintf("Opened project with %d dataset%s.", n, if (n == 1) "" else "s"), type = "message")
  }

  data_studio_server("data", store, goto, open_project)
  # The analysis pages run the same five-step process as the Problem Sets, on the student's own data.
  crumb <- function(cr) session$sendCustomMessage("crumb", list(crumb = cr))
  PAGE_MODES <- c("one", "two", "k", "crd", "rcbd", "lsd", "glsd", "fact", "twok", "confounded", "frac", "split")
  # Each analysis page (and the Problem Sets) is started the first time it is opened, not when the app loads:
  # building all ten of them at once made every student wait several seconds for the first screen.
  srv <- new.env()
  srv_get <- function(name) {
    if (is.null(srv[[name]])) srv[[name]] <- if (identical(name, "problems"))
      problems_server("problems", store, show_crumb = crumb, lang = function() input$lang,
        open_design = function(df, title) {
          ds <- new_dataset(title, df, source = "Problem Sets")
          store$datasets[[ds$id]] <- ds; store$active <- ds$id; store$grid_rev <- store$grid_rev + 1
          goto(list(page = "rcbd", dataset = ds$id, t = Sys.time()))
        })
      else problems_server(name, store, show_crumb = crumb, mode = name, lang = function() input$lang)
    srv[[name]]
  }
  LAZY_PAGES <- c(PAGE_MODES, "problems")

  desc <- desc_server("desc", store)
  advisor_server("advisor", goto, function(page, m) srv_get(page)$set_method(m))
  planner <- planner_server("planner")
  report_server("report", store, lang = function() input$lang)
  add_example <- function(ex) {
    ds <- example_dataset(ex); store$datasets[[ds$id]] <- ds; store$active <- ds$id; store$grid_rev <- store$grid_rev + 1; ds$id
  }
  learn <- learn_server("learn", show = function(k) session$sendCustomMessage("crumb", list(crumb = c("Practice", "Learn", LEARN[[k]]$nav))),
    open_example = function(o) {
      id <- if (!is.null(o$ex)) add_example(o$ex) else {
        d <- CLASS_EXAMPLES$crd$data
        ds <- if (identical(o$data, "two")) new_dataset("Fertilizer A vs B (class data)", d[d$Fertilizer %in% c("A", "B"), ], source = "Class example")
              else new_dataset("Fertilizer yields (class data)", d, source = "Class example")
        store$datasets[[ds$id]] <- ds; store$active <- ds$id; store$grid_rev <- store$grid_rev + 1; ds$id
      }
      goto(list(page = o$page, dataset = id, t = Sys.time()))
    })
  observe(session$sendCustomMessage("badge", list(id = "report-count", n = length(store$pins))))

  # Paper Replications: a saved analysis of a paper opens in its analysis page, through the same route as a shared
  # analysis; a "Back to the paper" bar then leads back to the paper while that page is on screen.
  paper_back <- reactiveVal(NULL)
  papers <- papers_server("papers", store, show_crumb = crumb,
    # called from inside the papers module: the analysis page is started (and restored) in the app's own session,
    # or its module would be namespaced under the papers module and never reach its page
    open_analysis = function(x, p) withReactiveDomain(session, {
      target <- if (x$page %in% LAZY_PAGES) srv_get(x$page)
      if (is.null(target)) { showNotification("This analysis belongs to a page this version does not have.", type = "error"); return() }
      x$intro_title <- sprintf("Paper %s: analysis opened", p$num)
      x$intro <- sprintf("The data, columns and settings of %s are loaded exactly as the group saved them. Follow the steps with Back and Next; the bar at the top leads back to the paper.", p$cite_short)
      case_back(NULL); paper_back(list(page = x$page, num = p$num, label = sprintf("Paper %s · %s", p$num, p$cite_short)))
      show_page(x$page); target$restore(x)
    }),
    open_project = function(f) withReactiveDomain(session, { open_project(f); show_page("data") }),
    open_data = function(name, df) withReactiveDomain(session, {
      ds <- new_dataset(name, df, source = "Paper Replications")
      store$datasets[[ds$id]] <- ds; store$active <- ds$id; store$grid_rev <- store$grid_rev + 1
      show_page("data"); showNotification(sprintf("%s is now in Data Studio.", name), type = "message")
    }))
  output$paper_back <- renderUI({
    b <- paper_back(); if (is.null(b) || !identical(input$pages, b$page)) return(NULL)
    div(class = "pp-back", icon("book", 15), span(tags$b("Paper Replications"), span(class = "pp-back-l", b$label)),
        div(class = "ml"), tags$button(class = "btn-k bs bsm", onclick = "Shiny.setInputValue('paper_back_go', Math.random(), {priority: 'event'})", icon("arrowl", 14), "Back to the paper"))
  })
  observeEvent(input$paper_back_go, { b <- paper_back(); paper_back(NULL); show_page("papers"); if (!is.null(b)) papers$open(b$num, 3) })

  # Case Lab: a case's saved analysis opens in its design page; the bar at the top leads back to the mission.
  case_back <- reactiveVal(NULL)
  cases <- cases_server("cases", store, show_crumb = crumb,
    open_analysis = function(x, cs, m) withReactiveDomain(session, {
      target <- if (x$page %in% LAZY_PAGES) srv_get(x$page)
      if (is.null(target)) { showNotification("This analysis belongs to a page this version does not have.", type = "error"); return() }
      x$note <- NULL; x$meta$note <- NULL   # the saved note states the result: it would answer the checkpoints
      x$intro_title <- sprintf("Case Lab: %s", cs$title)
      x$intro <- sprintf("Mission %d, %s. The data, columns and settings are loaded as the case sets them; follow the five steps, then use the bar at the top to go back to the checkpoints.", m$n, m$title)
      paper_back(NULL); case_back(list(page = x$page, id = cs$id, n = m$n, label = sprintf("%s · mission %d", cs$title, m$n)))
      show_page(x$page); target$restore(x)
    }),
    open_data = function(name, df) withReactiveDomain(session, {
      ds <- new_dataset(name, df, source = "Case Lab")
      store$datasets[[ds$id]] <- ds; store$active <- ds$id; store$grid_rev <- store$grid_rev + 1
      show_page("data"); showNotification(sprintf("%s is now in Data Studio.", name), type = "message")
    }))
  output$case_back <- renderUI({
    b <- case_back(); if (is.null(b) || !identical(input$pages, b$page)) return(NULL)
    div(class = "pp-back", icon("flag", 15), span(tags$b("Case Lab"), span(class = "pp-back-l", b$label)),
        div(class = "ml"), tags$button(class = "btn-k bs bsm", onclick = "Shiny.setInputValue('case_back_go', Math.random(), {priority: 'event'})", icon("arrowl", 14), "Back to the case"))
  })
  observeEvent(input$case_back_go, { b <- case_back(); case_back(NULL); show_page("cases"); if (!is.null(b)) cases$open(b$id, b$n) })

  # Ask Professor Riaz: each page tells the assistant what it is showing.
  ai_fns <- c(lapply(stats::setNames(LAZY_PAGES, LAZY_PAGES), function(m) function(...) srv_get(m)$ai(...)),
              list(desc = desc$ai, planner = planner$ai, learn = learn$ai, papers = papers$ai, cases = cases$ai,
                   report = function(full) {
                     pins <- store$pins
                     list(label = sprintf("your report (%d item%s)", length(pins), if (length(pins) == 1) "" else "s"), kind = "general",
                          text = if (full) paste0("Report builder. Pinned items in order: ",
                                                  if (length(pins)) paste(vapply(pins, function(p) p$title %||% p$kind %||% "item", ""), collapse = "; ") else "none yet", "."))
                   }))
  riaz_server("riaz", store, reactive(input$pages), ai_fns)

  observeEvent(goto(), {
    g <- goto()
    if (!is.null(g$paired) && g$page == "two") srv_get("two")$set_paired(g$paired)
    if (!is.null(g$dataset) && g$page %in% PAGE_MODES) srv_get(g$page)$use_dataset(g$dataset)
    show_page(g$page)
  })

  # Open an analysis someone shared (a .sdsa file or a code): the right page opens at the right step.
  observeEvent(input$open_share_ui, showModal(modalDialog(title = "Open a shared analysis", easyClose = TRUE,
    p(class = "small", "Choose the file a student sent you (it ends in .sdsa), or paste the code they sent. You will see their exact data, settings, wording and results, at the step they reached."),
    fileInput("share_file", NULL, accept = c(".sdsa", ".json", ".txt"), buttonLabel = "Choose file", placeholder = "A .sdsa file"),
    textAreaInput("share_code", NULL, rows = 4, width = "100%", placeholder = "Or paste the code here (it starts with SDS1:)"),
    footer = tagList(modalButton("Cancel"), actionButton("share_open", "Open", class = "btn-k bp")))))
  open_shared <- function(x) {
    target <- if (x$page %in% LAZY_PAGES) srv_get(x$page)
    if (is.null(target)) { showNotification("This analysis belongs to a page this version does not have.", type = "error"); return() }
    removeModal(); show_page(x$page); target$restore(x)
  }
  observeEvent(input$share_open, {
    x <- tryCatch({
      if (nzchar(trimws(input$share_code %||% ""))) share_decode(input$share_code)
      else if (!is.null(input$share_file)) share_read_file(input$share_file$datapath)
      else stop("Choose a file or paste a code first.")
    }, error = function(e) { showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    req(x); open_shared(x)
  })
  # a share link (address#share=code): the page hands over the code when it opens
  observeEvent(input$share_hash, {
    x <- tryCatch(share_decode(input$share_hash), error = function(e) { showNotification(paste("The share link could not be opened:", conditionMessage(e)), type = "error", duration = 10); NULL })
    req(x); open_shared(x)
  })

  # Sidebar badge with the number of datasets.
  observe(session$sendCustomMessage("badge", list(id = "data-count", n = length(store$datasets))))

  # Home
  output$home_ds <- renderUI({
    dss <- store$datasets
    if (!length(dss)) return(p(class = "small", style = "margin:8px 0 0", "Nothing yet. Upload a file or open a class example to begin."))
    tagList(lapply(rev(dss), function(d) div(class = "list-row", icon("table", 16),
      div(style = "flex:1;min-width:0", div(style = "font-weight:600", d$name),
          div(class = "small", sprintf("%d rows · %d columns · %s", nrow(drop_empty_rows(d$data)), ncol(d$data), d$source))))))
  })
  observeEvent(input$home_ex, {
    k <- input$home_ex
    ds <- example_dataset(k)
    store$datasets[[ds$id]] <- ds; store$active <- ds$id; store$grid_rev <- store$grid_rev + 1
    goto(list(page = DESIGNS[[CLASS_EXAMPLES[[k]]$design]]$page, dataset = ds$id, t = Sys.time()))
  })

  # Help
  observeEvent(input$help, showModal(modalDialog(
    title = "About StatDesign Studio", easyClose = TRUE, footer = modalButton("Close"),
    p("A no-code tool for the KFUPM Experimental Design course. Bring your data into Data Studio, choose a design, map your columns, and run the analysis."),
    tags$ol(class = "small", style = "padding-left:18px",
            tags$li("Data Studio: upload Excel or CSV, pick the sheet, or type and paste data."),
            tags$li("Choose an analysis from the sidebar (One sample, Two samples, k samples, CRD, RCBD, Latin Square, Graeco-Latin Square or Factorial)."),
            tags$li("Pick the dataset and say which column is the response, the treatment and the blocks."),
            tags$li("Follow the five steps: hypotheses, significance level, information available, test and decision (post-hoc and assumption checks for designs with three or more treatments)."),
            tags$li("If an ANOVA assumption fails, the process restarts with the rank test: Kruskal-Wallis, Friedman or Quade's test."),
            tags$li("At the end of an analysis you can download the worked solution (PDF) and an R script."),
            tags$li("Not sure which test? The Test Advisor asks a few questions and opens the right page.")),
    p(class = "small", "Save project downloads a file with your datasets and settings. Open it later from Data Studio, Open project.")
  )))

  # Save project
  output$save_project <- downloadHandler(
    filename = function() sprintf("statdesign-project-%s.sdproj", format(Sys.Date())),
    content = function(file) {
      dss <- lapply(unname(store$datasets), function(d) list(
        id = d$id, name = d$name, columns = names(d$data), data = unname(as.list(d$data)),
        types = unname(as.list(d$types[names(d$data)])), source = d$source, sheet = d$sheet, file = d$file,
        notes = as.list(d$notes), ignored = as.list(d$ignored)))
      jsonlite::write_json(list(app = "StatDesign Studio", version = 1, saved = format(Sys.time()), datasets = dss, analyses = list()),
                           file, auto_unbox = TRUE, null = "null", na = "null", digits = NA, pretty = TRUE)
    })
}

shinyApp(ui, server)
