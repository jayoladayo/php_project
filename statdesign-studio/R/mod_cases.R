# Case Lab (sidebar, under Practice): practical scenarios from Industrial and Systems Engineering and Statistics,
# each a short campaign of missions. A mission has a problem, its data, the saved analysis (re-run live on this version
# of the app and opened in the matching design page at the five steps), checkpoint questions, a hint and the expert reading.
# The progress (XP, rank, badges, the designs used) is the student's own and lives in the browser (www/cases.js); the
# answers are checked here, on the server, so the answer key is never sent with the page.

cl_stars <- function(n) span(class = "cl-stars", `aria-label` = sprintf("Difficulty %d of 3", n),
                              lapply(1:3, function(i) span(class = if (i <= n) "on" else "", icon("star", 13, 2))))

cl_meta_json <- function() {
  cs <- cases_all()
  jsonlite::toJSON(list(
    ranks = lapply(seq_len(nrow(CASE_RANKS)), function(i) list(xp = CASE_RANKS$xp[i], name = CASE_RANKS$name[i])),
    cases = lapply(unname(cs), function(c) list(id = c$id, title = c$title, dept = c$dept, bonus = 50,
      missions = lapply(c$missions, function(m) list(xp = m$xp, nq = length(m$qs), design = m$design)))),
    designs = unique(unlist(lapply(cs, function(c) vapply(c$missions, `[[`, "", "design"))))), auto_unbox = TRUE)
}

cases_ui <- function(id) {
  ns <- NS(id)
  tagList(
    tags$script(HTML(sprintf("window.CL_META = %s; window.CL_NS = '%s';", cl_meta_json(), id))),
    tabsetPanel(id = ns("views"), type = "hidden", selected = "list",
      tabPanelBody("list",
        div(class = "cl-hero",
            div(class = "cl-hero-main",
                span(class = "tag cl-tag", icon("flag", 13), "Case Lab"),
                h1("Solve real cases. Earn your rank."),
                p("Five practical scenarios from Industrial & Systems Engineering and Statistics. Read the brief, run the right design in the app, answer the checkpoints and earn XP. Every case crosses several designs: CRD, RCBD, Latin squares, factorials, split-plots and more."),
                div(class = "hrow cl-hero-act",
                    tags$button(class = "btn-k bgld", onclick = "CL.startNext()", icon("play", 15), span(id = "cl-cta", "Start your first case")),
                    tags$button(class = "btn-k bghero", onclick = "CL.resetAll()", icon("x", 14), "Reset progress"))),
            div(class = "cl-rank", `aria-live` = "polite",
                div(class = "cl-rank-top", div(class = "cl-medal", icon("star", 26, 2)), div(div(class = "cl-rank-l", "Your rank"), div(class = "cl-rank-n", id = "cl-rank-name", "Apprentice"))),
                div(class = "cl-xpbar", div(id = "cl-xp-fill", class = "cl-xp-fill")),
                div(class = "cl-xp-row", span(id = "cl-xp", "0 XP"), span(id = "cl-next", "200 XP to Analyst")),
                div(class = "cl-xp-note", "Saved in this browser only: a different browser or device starts from zero."))),
        div(class = "cl-stats",
            div(class = "cl-stat", div(class = "cl-sv", id = "cl-s-cases", "0"), div(class = "cl-sl", "cases solved")),
            div(class = "cl-stat", div(class = "cl-sv", id = "cl-s-missions", "0"), div(class = "cl-sl", "missions complete")),
            div(class = "cl-stat", div(class = "cl-sv", id = "cl-s-designs", "0"), div(class = "cl-sl", "designs in your passport")),
            div(class = "cl-stat", div(class = "cl-sv", id = "cl-s-badges", "0"), div(class = "cl-sl", "badges earned"))),
        kcard(class = "cl-passport", div(class = "hrow", ico_box("map", "ig", 18), div(h3(class = "ct", "Design passport"), span(class = "small", "A design lights up when you complete a mission that uses it.")),
                                         div(class = "ml cl-pp-count", id = "cl-pp-count")),
              div(class = "cl-stamps", id = "cl-stamps")),
        div(class = "hrow cl-filterbar", span(class = "cl-fl", "Show"),
            lapply(list(c("all", "All cases"), c("ise", "Industrial & Systems Eng."), c("stat", "Statistics")), function(f)
              tags$button(class = paste("cl-chipbtn", if (f[1] == "all") "on"), `data-f` = f[1], onclick = sprintf("CL.filter('%s')", f[1]), f[2]))),
        uiOutput(ns("cards")),
        kcard(class = "cl-badges-card", div(class = "hrow", ico_box("star", "ig", 18), div(h3(class = "ct", "Badges"), span(class = "small", "Earned by what you do, not by clicking: a perfect mission, a case solved without hints, designs covered."))),
              div(class = "cl-badges", id = "cl-badges"))),
      tabPanelBody("detail", uiOutput(ns("detail"))))
  )
}

cases_server <- function(id, store, show_crumb, open_analysis, open_data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    C <- cases_all()
    sel <- reactiveVal(NULL); mi <- reactiveVal(1)
    view <- function(v, crumb) { updateTabsetPanel(session, "views", selected = v); show_crumb(crumb); session$sendCustomMessage("scroll_top", list()) }
    open_case <- function(cid, at = 1) {
      if (!is.character(cid) || length(cid) != 1L || is.null(C[[cid]])) return()
      sel(cid); mi(at); view("detail", c("Practice", "Case Lab", C[[cid]]$title))
      session$sendCustomMessage("cl_paint", list())
    }
    observeEvent(input$pick, open_case(input$pick))
    observeEvent(input$mission, { j <- suppressWarnings(as.integer(input$mission)); req(length(j) == 1L, !is.na(j), !is.null(sel()), j >= 1L, j <= length(C[[sel()]]$missions)); mi(j); session$sendCustomMessage("scroll_top", list()); session$sendCustomMessage("cl_paint", list()) })
    observeEvent(input$back, { view("list", c("Practice", "Case Lab")); session$sendCustomMessage("cl_paint", list()) })
    observeEvent(input$answer, {
      a <- input$answer; r <- tryCatch(case_check(a$c, a$m, a$q, a$choice), error = function(e) NULL); req(r)
      session$sendCustomMessage("cl_answer", c(a[c("c", "m", "q", "choice")], list(ok = r$ok, ans = r$ans, why = r$why)))   # ans and why are NULL for a wrong answer
    })

    # ---------- The list ----------
    output$cards <- renderUI({
      div(class = "cl-grid", lapply(C, function(cs) {
        d <- CASE_DEPT[[cs$dept]]
        tags$a(class = "kcard cl-card", href = "#", `data-dept` = cs$dept, `data-case` = cs$id, style = sprintf("--cc:%s", cs$color),
               onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'}); return false;", ns("pick"), cs$id),
               div(class = "cl-card-top", div(class = "cl-ic", icon(cs$icon, 22, 2)), div(class = "cl-card-tags", span(class = "pill neu", d$short), cl_stars(cs$level))),
               div(class = "cl-ct", cs$title), div(class = "cl-cf", cs$field),
               div(class = "cl-cd", cs$tagline),
               div(class = "cl-route", lapply(seq_along(cs$missions), function(j) tagList(if (j > 1) icon("arrowr", 12), span(class = "chip", cs$missions[[j]]$design)))),
               div(class = "cl-meta", span(icon("flag", 13), sprintf("%d missions", length(cs$missions))), span(icon("clock", 13), sprintf("~%d min", cs$minutes)), span(icon("star", 13), sprintf("up to %d XP", cs$xp))),
               div(class = "cl-prog", div(class = "cl-prog-fill", `data-fill` = cs$id)),
               div(class = "cl-card-go", span(`data-go` = cs$id, "Start case"), icon("arrowr", 15)))
      }))
    })

    # ---------- One case ----------
    tile <- function(label, value, sub = NULL) div(class = "ps-tile", div(class = "ps-tl", label), div(class = "ps-tv", value), if (!is.null(sub)) div(class = "ps-ts", sub))
    tbl <- function(df) if (!is.null(df) && nrow(df)) div(class = "tscroll", html_table(df))
    live_result <- function(cs, key, j) {
      x <- cs$analyses[[key]]; if (is.null(x)) return(NULL)
      ck <- paper_check(x); m_page <- PS_MODES[[x$page]]$title %||% x$page
      res <- if (!isTRUE(ck$ok)) note(kind = "e", ic = "alert", sprintf("This analysis could not be run on this version of the app: %s", ck$msg %||% "unknown error"))
      else {
        r <- ck$res; now <- ck$now; fact <- ps_is_fact(ck$kind); failed <- unlist(now$failed)
        sig <- if (fact) sum(r$effects$p < r$alpha, na.rm = TRUE) else NA
        tagList(div(class = "grid g4 cl-tiles",
          tile("Test", r$t$name %||% now$test, now$layout),
          if (fact) tile("Effects significant", sprintf("%d of %d", sig, nrow(r$effects)), sprintf("at α = %s", format(r$alpha)))
          else tile("P-value", ps_pe(r$p), sprintf("%s · α = %s", if (isTRUE(r$reject)) "reject H0" else "do not reject H0", format(r$alpha))),
          if (!is.null(now$assumptions_ok)) tile("Assumptions", if (isTRUE(now$assumptions_ok)) "All hold" else "Not all hold", if (length(failed)) paste("Failed:", paste(failed, collapse = ", ")) else "normality, variance, independence"),
          tile("Observations", ck$n, sprintf("%d columns", ncol(x$data)))),
          if (!is.null(r$anova_df)) tags$details(class = "pp-anova", tags$summary(icon("table", 14), tags$b("ANOVA table"), span(class = "small", " · computed now by the app")), tbl(r$anova_df)))
      }
      div(class = "cl-an",
          div(class = "hrow", style = "align-items:flex-start",
              div(style = "flex:1;min-width:220px", span(class = "pp-an-n", sprintf("Analysis in the app · %s page", m_page)), h3(class = "ct", x$title %||% x$key)),
              if (isTRUE(ck$same)) pill("Identical to the saved analysis", "pass", "check")),
          div(class = "cl-statement", lapply(as.character(x$meta$statement), p)), res,
          div(class = "col cl-an-cols", style = "gap:8px",
              h3(class = "ct", "What each column is"), tbl(paper_roles(x)),
              div(class = "kv-row", span("Significance level"), span(format(x$state$s$alpha %||% 0.05)))),
          div(class = "hrow", tags$button(class = "btn-k bp", onclick = sprintf("CL.unlock('%s',%d); Shiny.setInputValue('%s', {c: '%s', k: '%s', t: Math.random()}, {priority: 'event'})", cs$id, j, ns("open_an"), cs$id, key),
                                          icon("play", 15), "Solve it in the 5 steps"),
              span(class = "small", sprintf("Opens the %s page with the data, columns and settings of this case.", m_page))))
    }
    output$detail <- renderUI({
      cs <- C[[sel() %||% ""]]; req(cs); j <- mi(); m <- cs$missions[[j]]; d <- CASE_DEPT[[cs$dept]]
      df <- case_read_csv(file.path(CASES_DIR, cs$id, "data", m$data))
      tagList(
        div(class = "cl-dhead", style = sprintf("--cc:%s", cs$color),
            tags$button(class = "btn-k bgh bsm", onclick = sprintf("Shiny.setInputValue('%s', Math.random(), {priority: 'event'})", ns("back")), icon("arrowl", 14), "All cases"),
            div(class = "hrow", style = "margin-top:10px", div(class = "cl-ic big", icon(cs$icon, 26, 2)),
                div(style = "flex:1;min-width:240px", div(class = "hrow", span(class = "pill neu", d$label), cl_stars(cs$level), span(class = "small", sprintf("%s · ~%d min · %d XP", cs$field, cs$minutes, cs$xp))),
                    h2(class = "cl-title", cs$title)),
                div(class = "cl-dxp", div(id = "cl-case-xp", "0 XP"), div(class = "cl-xpbar sm", div(class = "cl-xp-fill", `data-case-fill` = cs$id))))),
        # The brief
        kcard(class = "cl-brief", style = sprintf("--cc:%s", cs$color),
              div(class = "split",
                  div(h3(class = "ct", icon("book", 15), " The situation"), lapply(cs$story, function(s) p(class = "pp-p", s)),
                      div(class = "cl-quote", icon("chat", 15), span(cs$stakeholder))),
                  div(class = "col", style = "gap:12px",
                      div(h3(class = "ct", "Objective"), p(class = "pp-p", cs$objective)),
                      div(h3(class = "ct", "What you deliver"), p(class = "pp-p", cs$deliverable)),
                      div(h3(class = "ct", "Skills you practise"), div(class = "hrow", style = "gap:6px", lapply(cs$skills, function(s) span(class = "chip", s))))))),
        # Mission stepper
        div(class = "cl-steps", role = "tablist", lapply(seq_along(cs$missions), function(i) {
          mm <- cs$missions[[i]]
          tags$button(class = paste("cl-step", if (i == j) "on"), role = "tab", `aria-selected` = tolower(i == j), `data-m` = i, `data-case` = cs$id,
                      onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("mission"), i),
                      span(class = "cl-step-n", i), div(span(class = "cl-step-t", mm$title), span(class = "cl-step-s", mm$design)), span(class = "cl-step-st", `data-st` = sprintf("%s|%d", cs$id, i)))
        })),
        div(class = "cl-mission",
            div(class = "cl-mcol",
                kcard(div(class = "hrow", span(class = "pill pass", sprintf("Mission %d of %d", j, length(cs$missions))), span(class = "pill neu", m$design), span(class = "pill gold", icon("star", 12), sprintf("%d XP", m$xp))),
                      h2(class = "cl-mt", m$title), p(class = "pp-p", m$brief)),
                kcard(h3(class = "ct", icon("table", 15), " The data"), p(class = "small", sprintf("%s · simulated for teaching from a documented model; the company and the people are fictional.", m$data)),
                      if (!is.null(df)) tagList(
                        div(class = "tscroll pp-preview ps-data", html_table(utils::head(df, 8))),
                        if (nrow(df) > 8) tags$details(class = "pp-more", tags$summary(sprintf("Show all %d rows", nrow(df))), div(class = "tscroll pp-preview ps-data", html_table(df))),
                        div(class = "hrow", style = "margin-top:10px",
                            tags$a(class = "btn-k bs bsm", href = case_file_url(cs, "data", m$data), download = m$data, icon("download", 14), "CSV"),
                            tags$button(class = "btn-k bs bsm", onclick = sprintf("Shiny.setInputValue('%s', {c: '%s', f: '%s', t: Math.random()}, {priority: 'event'})", ns("to_studio"), cs$id, m$data), icon("database", 14), "Open in Data Studio")))),
                lapply(m$keys, function(k) kcard(live_result(cs, k, j)))),
            div(class = "cl-qcol",
                kcard(class = "cl-quiz", `data-gate` = sprintf("%s|%d", cs$id, j), div(class = "hrow", ico_box("question", "ig", 18), div(h3(class = "ct", "Checkpoints"), span(class = "small", "Run the analysis below first, then answer. First try = 10 XP, a later try = 4 XP.")),
                                              div(class = "ml cl-qprog", `data-qprog` = sprintf("%s|%d", cs$id, j))),
                      div(class = "cl-gate", icon("lock", 16), span("The checkpoints open once you have run the analysis."),
                          tags$button(class = "btn-k bs bsm", onclick = sprintf("CL.unlock('%s',%d)", cs$id, j), "I have run it: unlock")),
                      div(class = "cl-qbody", lapply(seq_along(m$qs), function(qi) { q <- m$qs[[qi]]
                        div(class = "cl-q", `data-q` = sprintf("%s|%d|%d", cs$id, j, qi),
                            div(class = "cl-qt", span(class = "cl-qn", qi), q$q),
                            div(class = "cl-opts", lapply(seq_along(q$opts), function(oi) tags$button(class = "cl-opt", `data-o` = oi, onclick = sprintf("CL.answer('%s',%d,%d,%d)", cs$id, j, qi, oi), span(class = "cl-ol", LETTERS[oi]), span(q$opts[oi])))),
                            div(class = "cl-why", `aria-live` = "polite"))
                      }),
                      div(class = "cl-hintbox", tags$button(class = "btn-k bs bsm", `data-hint` = sprintf("%s|%d", cs$id, j), onclick = sprintf("CL.hint('%s',%d)", cs$id, j), icon("wand", 14), "Show a hint (−5 XP)"),
                          div(class = "cl-hint", `data-hint-text` = sprintf("%s|%d", cs$id, j), hidden = NA, icon("info", 14), span(m$hint))))),
                div(class = "cl-reading", `data-reading` = sprintf("%s|%d", cs$id, j),
                    kcard(class = "cl-locked-card", div(class = "cl-lock", icon("lock", 18), div(tags$b("Expert reading"), span(class = "small", " Unlocks when you have answered every checkpoint."))),
                          div(class = "cl-reading-body", h3(class = "ct", icon("spark", 15), " Expert reading"), lapply(m$reading, function(s) p(class = "pp-p", s)),
                              div(class = "hrow", style = "margin-top:10px",
                                  if (j < length(cs$missions)) tags$button(class = "btn-k bp", onclick = sprintf("Shiny.setInputValue('%s', %d, {priority: 'event'})", ns("mission"), j + 1L), "Next mission", icon("arrowr", 15))
                                  else tags$button(class = "btn-k bp", onclick = sprintf("Shiny.setInputValue('%s', Math.random(), {priority: 'event'})", ns("back")), "Back to all cases", icon("arrowr", 15))))))))
        ,
        div(class = "cl-debrief", `data-debrief` = cs$id,
            kcard(class = "cl-victory", div(class = "cl-lock", icon("lock", 18), div(tags$b("Case debrief"), span(class = "small", " Complete every mission to unlock the debrief and the PhD challenge."))),
                  div(class = "cl-victory-body", div(class = "cl-medal big", icon("star", 30, 2)), h2(class = "cl-title", "Case solved"), p(class = "pp-p", id = "cl-vic-xp", ""),
                      h3(class = "ct", "What the case teaches"), lapply(cs$debrief, function(s) p(class = "pp-p", s)),
                      div(class = "note i", icon("flask", 16), div(tags$b("Challenge. "), cs$challenge)),
                      div(class = "hrow", style = "margin-top:12px", tags$button(class = "btn-k bp", onclick = sprintf("Shiny.setInputValue('%s', Math.random(), {priority: 'event'})", ns("back")), "Pick the next case", icon("arrowr", 15)))))))
    })
    observeEvent(input$open_an, {
      o <- input$open_an; req(is.character(o$c), length(o$c) == 1L, is.character(o$k), length(o$k) == 1L); cs <- C[[o$c]]; req(cs); x <- cs$analyses[[o$k]]; req(x)
      open_analysis(x, cs, cs$missions[[mi()]])
    })
    observeEvent(input$to_studio, {
      o <- input$to_studio; req(is.character(o$c), length(o$c) == 1L); cs <- C[[o$c]]; req(cs, is.character(o$f), length(o$f) == 1L, o$f %in% vapply(cs$missions, `[[`, "", "data"))
      df <- case_read_csv(file.path(CASES_DIR, cs$id, "data", o$f))
      if (is.null(df)) { showNotification("The file could not be read.", type = "error"); return() }
      open_data(sprintf("Case Lab · %s – %s", cs$title, sub("\\.csv$", "", o$f)), df)
    })
    list(
      open = function(cid, at = 1) open_case(cid, at),
      ai = function(full) {
        i <- sel()
        if (is.null(i) || !identical(isolate(input$views), "detail"))
          return(list(label = "the Case Lab list", kind = "general", text = if (full) paste0(
            "The student is browsing the Case Lab: five practical scenarios (three Industrial & Systems Engineering, two Statistics), each solved with several designs of the app and with checkpoint questions that earn XP. Cases: ",
            paste(vapply(C, function(c) sprintf("%s (%s; designs: %s)", c$title, CASE_DEPT[[c$dept]]$short, paste(vapply(c$missions, `[[`, "", "design"), collapse = ", ")), ""), collapse = " | "),
            ". Guide the student to reason about the design and the assumptions; do not simply give the answers to the checkpoint questions.")))
        cs <- C[[i]]; j <- isolate(mi()); m <- cs$missions[[j]]
        list(label = sprintf("Case Lab: %s, mission %d", cs$title, j), kind = "general",
             text = if (full) paste0("Case Lab, case '", cs$title, "' (", CASE_DEPT[[cs$dept]]$label, "). Situation: ", paste(cs$story, collapse = " "), " Mission ", j, ": ", m$title, " (", m$design, "). ", m$brief, " Problem: ",
                                     paste(as.character(cs$analyses[[m$key]]$meta$statement), collapse = " "),
                                     " The student answers checkpoint questions in the page and earns XP: help them reason with the assumptions and the design, and do not reveal the answers directly."))
      })
  })
}

cases_banner <- function() {
  C <- tryCatch(cases_all(), error = function(e) list())
  if (!length(C)) return(NULL)
  tags$a(class = "kcard pp-banner cl-banner", href = "#", onclick = nav_js("cases"),
         ico_box("flag", "ig", 22),
         div(class = "pp-banner-txt", div(class = "pc-t", "Case Lab"),
             div(class = "pc-d", sprintf("%d practical cases from Industrial & Systems Engineering and Statistics, each solved across several designs, with checkpoints, XP and ranks.", length(C)))),
         div(class = "pp-banner-chips", lapply(c("Fractional", "2^k", "RCBD", "Latin", "Split-plot", "CRD"), function(s) span(class = "chip", s))),
         span(class = "pc-go", "Enter the Case Lab", icon("arrowr", 15)))
}
