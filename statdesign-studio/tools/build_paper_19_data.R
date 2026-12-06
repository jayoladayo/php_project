# Builds the data file, the saved analysis and the app output of paper 19 (Gachoki et al. 2022). Run from the app folder: Rscript tools/build_paper_19_data.R
suppressMessages({ library(shiny); library(bslib); library(ggplot2) })
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = TRUE)
wr <- function(path, lines) { dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE); writeLines(lines, path, useBytes = TRUE) }
wcsv <- function(df, path) { dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE); utils::write.csv(df, path, row.names = FALSE, fileEncoding = "UTF-8") }
SAVED <- "2026-12-06 12:00"
P <- "papers"
sdsa <- function(path, page, from, title, statement, roles, labels, test, note, data, settings = list(), ph = "tukey", target = "mean") {
  full <- list(response = "", treatment = "", factorB = "", factorC = "", factorD = "", factorE = "", block = "", row = "", column = "", greek = "")
  roles <- modifyList(full, roles)
  for (n in names(data)) if (!identical(n, roles$response)) data[[n]] <- as.character(data[[n]])
  m <- list(id = "custom", chapter = 0, num = "Custom", title = title, statement = statement, parts = character(0), data = data, display = data, roles = roles,
            labels = labels, settings = modifyList(list(alpha = 0.05, alt = "two.sided"), settings), target = target, source = "Paper replication", control = NULL)
  st <- ps_structure(m$data, m$roles); kind <- ps_kind(st, m); stopifnot(!is.na(kind))
  s <- modifyList(ps_default_settings(m, kind), c(list(posthoc = ph), settings["pool_sel"])); s <- Filter(Negate(is.null), s)
  hyp <- function(fam) if (ps_is_fact(kind)) lapply(ps_fact_hypotheses(st, m, fam), function(h) list(h0 = h$h0, h1 = h$h1)) else ps_hypotheses(kind, st, m, s, fam)
  h <- if (ps_is_fact(kind)) NULL else hyp("param"); hn <- if (ps_is_fact(kind)) NULL else hyp("nonpar")
  sv <- list(s = s, h0 = h$h0, h1 = h$h1, hs0 = h$h0, hs1 = h$h1, h0n = hn$h0, h1n = hn$h1, hs0n = hn$h0, hs1n = hn$h1,
             fh = if (ps_is_fact(kind)) hyp("param"), fhn = if (ps_is_fact(kind)) hyp("nonpar"), test = test, test_user = FALSE, ph = ph, step = 5, seen = 5)
  sm <- ps_share_summary(m, s, test)
  meta <- m[c("title", "statement", "parts", "roles", "labels", "settings", "target", "control", "random_blocks", "design", "random_wp")]
  meta$random_wp <- isTRUE(settings$random_wp); meta$random_blocks <- NULL; meta$design <- NULL
  x <- list(app = "StatDesign Studio", kind = "analysis", version = 1, saved = SAVED, from = from, note = note, page = page, problem_id = "custom", title = title, edited = FALSE,
            meta = meta, data = data, state = sv, summary = sm)
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(as.character(jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = NA, dataframe = "columns", pretty = TRUE)), path, useBytes = TRUE)
  res <- ps_run_test(kind, test, st, m, s); out <- c(sprintf("StatDesign Studio output - %s", title), sprintf("Layout: %s. Test: %s. alpha = %s", PS_KIND_LABEL[[kind]], res$t$name %||% test, format(s$alpha)), "")
  if (!is.null(res$anova_df)) out <- c(out, "ANOVA table", utils::capture.output(print(res$anova_df, row.names = FALSE)), "")
  else out <- c(out, utils::capture.output(print(ps_test_table(res), row.names = FALSE)), "")
  if (ps_multi(kind)) { a <- tryCatch(ps_assumptions(kind, st, s, test), error = function(e) NULL)
    if (!is.null(a)) out <- c(out, "Assumption checks on the residuals", utils::capture.output(print(a$normality, row.names = FALSE)), utils::capture.output(print(a$variance, row.names = FALSE)), utils::capture.output(print(a$independence, row.names = FALSE)), "",
             sprintf("All assumptions hold: %s%s", a$all_ok, if (!a$all_ok) paste0(" (not satisfied: ", paste(a$failed, collapse = ", "), ")") else "")) }
  list(file = path, out = out, summary = sm, res = res, kind = kind)
}
save_out <- function(r, path) wr(path, r$out)
DIR <- file.path(P, "19_Factorial_Tree_Seedlings_pH_Calcium_Gachoki2022_IJPSAT")
# Table 1 of the paper: seedling height (cm) after three weeks, three seedlings per pH x calcium cell (as printed)
t1 <- list("4" = list(c(5.2, 5.4, 6.3), c(7.4, 7, 7.6), c(6.3, 6.7, 6.1)), "5" = list(c(7.1, 7.4, 7.5), c(7.4, 7.3, 7.1), c(7.3, 7.5, 7.2)),
           "6" = list(c(7.6, 7.2, 7.4), c(7.6, 7.5, 7.8), c(7.2, 7.5, 7)), "7" = list(c(7.2, 7.5, 7.2), c(7.4, 7, 6.9), c(6, 6.6, 6.4)))
d19 <- do.call(rbind, lapply(names(t1), function(p) do.call(rbind, lapply(1:3, function(j) data.frame(`Soil pH` = as.numeric(p), `Calcium (g per m²)` = c(10, 20, 30)[j], Seedling = 1:3,
                `Height as printed (cm)` = t1[[p]][[j]], check.names = FALSE)))))
d19$`Height used (cm)` <- ifelse(d19$`Soil pH` == 4 & d19$`Calcium (g per m²)` == 10 & d19$`Height as printed (cm)` == 5.4, 5.9, d19$`Height as printed (cm)`)
wcsv(d19, file.path(DIR, "data", "Gachoki2022_tree_seedlings_36_heights_Table1.csv"))
a19 <- d19[c("Soil pH", "Calcium (g per m²)", "Height used (cm)")]
r19 <- sdsa(file.path(DIR, "analysis", "Gachoki2022_seedling_height_pH_calcium_factorial.sdsa"), "fact", "Gachoki2022_seedling_height_pH_calcium_factorial",
  "Gachoki, Macharia, Ndung'u & Ayubu (2022) – height of tree seedlings, 4 soil pH levels × 3 calcium amounts, 3 seedlings per cell",
  "Tree seedlings were grown at four soil pH levels (4, 5, 6, 7) and three calcium amounts (10, 20, 30 g per m²), with three seedlings per combination (36 seedlings). The response is the height (cm) after three weeks. The value 5.4 of the pH 4 / calcium 10 cell is read as 5.9 (see the README). pH and calcium are treated as categories; test pH, calcium and their interaction at the 5 % level.",
  list(response = "Height used (cm)", treatment = "Soil pH", factorB = "Calcium (g per m²)", levels = list(treatment = c("4", "5", "6", "7"), factorB = c("10", "20", "30"))),
  list(response = "seedling height", unit = "cm", treatment = "soil pH", factorB = "calcium"), "anova",
  "With pH and calcium as categories (3 and 2 df) the three effects are all significant: pH F = 20.96, calcium F = 11.32, interaction F = 8.18, error 24 df. The paper's Table 5 instead fits pH and calcium as numeric variables with 1 df each; that table is reproduced in the R check (SS 0.813, 0.120, 1.704, residual 9.345 on 32 df), and its printed p-values for pH and calcium are wrong.",
  a19)
save_out(r19, file.path(DIR, "analysis", "StatDesign_app_output_seedling_height.txt"))
