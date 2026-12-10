# Home page.

# The five steps every analysis follows (shown on the home page and at the start of every analysis).
FIVE_STEPS <- list(
  list("Hypotheses"),
  list("Significance level", "How sure you need to be (α)"),
  list("Information available", "What the data and the design tell us"),
  list("Test", "The right test, run for you"),
  list("Decision", "Reject H0 or not, three ways"))

# One launcher tile: icon and name, nothing else.
tile_link <- function(page, ic, title) tags$a(class = "kcard acard tile", href = "#", onclick = nav_js(page), ico_box(ic, "ig", 20), div(class = "at", title))

home_ui <- function() {
  tagList(
    div(class = "hero",
        div(class = "hero-main",
            tags$img(class = "hero-logo", src = "kfupm_logo.svg", alt = "KFUPM"),
            h1("Analyse any designed experiment."),
            div(class = "hrow",
                tags$button(class = "btn-k bgld", onclick = nav_js("data"), icon("upload", 15), "Start with your data"),
                tags$button(class = "btn-k bghero", onclick = nav_js("problems"), icon("clipboard", 15), "Practise"))),
        div(class = "hero-process", div(class = "hp-t", "5 steps"),
            lapply(seq_along(FIVE_STEPS), function(i) div(class = "hp-row", span(class = "hp-n", i), div(class = "hp-h", FIVE_STEPS[[i]][[1]]))))),
    div(class = "col", h2(class = "ct home-h", "Start"),
        div(class = "grid g4 tiles",
            tile_link("data", "database", "Data Studio"), tile_link("advisor", "compass", "Test Advisor"),
            tile_link("problems", "clipboard", "Problem Sets"), tile_link("cases", "flag", "Case Lab"),
            tile_link("papers", "journal", "Paper Replications"), tile_link("learn", "book", "Learn"),
            tile_link("planner", "map", "Design Planner"), tile_link("report", "file", "Report"))),
    div(class = "col", h2(class = "ct home-h", "Designs"),
        div(class = "grid g4 tiles",
            tile_link("crd", "shuffle", "CRD"), tile_link("rcbd", "rows", "RCBD"), tile_link("lsd", "grid", "Latin Square"), tile_link("glsd", "grid4", "Graeco-Latin Square"),
            tile_link("fact", "cross", "Factorial"), tile_link("twok", "cross", "2^k Factorial"), tile_link("confounded", "cross", "Confounded 2^k"), tile_link("frac", "cross", "Fractional Factorial"),
            tile_link("split", "layers", "Split-Plot"))),
    div(class = "col", h2(class = "ct home-h", "Tests"),
        div(class = "grid g4 tiles",
            tile_link("desc", "bar", "Descriptive statistics"), tile_link("one", "target", "One sample"), tile_link("two", "columns", "Two samples"), tile_link("k", "layers", "k samples"))),
    div(class = "col", h2(class = "ct home-h", "Team"),
        div(class = "tm-strip", lapply(TEAM, function(m)
          tags$a(class = "kcard acard tile tm-tile", href = "#", onclick = team_js(m$id), team_avatar(m), div(class = "at", m$name)))))
  )
}
