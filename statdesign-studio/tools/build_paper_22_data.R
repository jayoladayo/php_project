# Builds the data file, the saved analysis and the app output of paper 22 (Saleem 2025). Run from the app folder: Rscript tools/build_paper_22_data.R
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
DIR <- file.path(P, "22_Confounded_Cotton_Roots_Saleem2025_QJAE")
# Table 1 of the paper: mean number of roots per plant, eight treatment combinations in five blocks (the replicates)
tab <- rbind(c(0, 0, 0, 11, 10, 7, 12, 13), c(0, 0, 1, 12, 9, 23, 15, 15), c(0, 1, 0, 10, 11, 9, 20, 11), c(0, 1, 1, 12, 13, 13, 17, 10),
             c(1, 0, 0, 13, 13, 11, 9, 16), c(1, 0, 1, 14, 15, 14, 11, 15), c(1, 1, 0, 19, 20, 17, 14, 21), c(1, 1, 1, 20, 24, 23, 12, 23))
lab <- function(a, b, cc) { s <- paste0(c("a", "b", "c")[c(a, b, cc) == 1], collapse = ""); if (nzchar(s)) s else "(1)" }
rows <- list()
for (r in 1:5) for (i in 1:8) { a <- tab[i, 1]; b <- tab[i, 2]; cc <- tab[i, 3]
  rows[[length(rows) + 1]] <- data.frame(Replicate = paste0("R", r), Block = paste0("R", r, " B", if ((2 * a - 1) * (2 * b - 1) * (2 * cc - 1) < 0) 1 else 2),
    `Treatment combination` = lab(a, b, cc), A = 2 * a - 1, B = 2 * b - 1, C = 2 * cc - 1, `Roots per plant (mean number)` = tab[i, 3 + r], check.names = FALSE) }
d22 <- do.call(rbind, rows)
wcsv(d22, file.path(DIR, "data", "Saleem2025_cotton_roots_40_plots_Table1.csv"))
LV <- c("-1", "1")
r22 <- sdsa(file.path(DIR, "analysis", "Saleem2025_cotton_roots_complete_confounding_ABC.sdsa"), "confounded", "Saleem2025_cotton_roots_complete_confounding_ABC",
  "Saleem (2025) – cotton roots per plant, 2^3 in five replicates of two blocks, ABC confounded in every replicate (complete confounding)",
  "A 2^3 factorial (A = nitrogen fertilizer level, B = herbicide type, C = cotton variety, each at two levels) was grown in five replicates. Each replicate is split into two blocks of four plots with the three-factor interaction ABC confounded with the blocks in every replicate (blocks (1), ab, ac, bc and a, b, c, abc). The response is the mean number of roots per plant. Analyse with the ten within-replicate blocks as blocks. Test at the 5 % level.",
  list(response = "Roots per plant (mean number)", treatment = "A", factorB = "B", factorC = "C", block = "Block", levels = list(treatment = LV, factorB = LV, factorC = LV)),
  list(response = "roots per plant", unit = "", treatment = "nitrogen", factorB = "herbicide", factorC = "variety", block = "block"), "anova",
  "ABC is confounded with the blocks in all five replicates, so it cannot be estimated: 6 of the 7 factorial contrasts are estimable. The ten block intercepts and the five replicate means leave 24 df of error (MSE 15.117). Nitrogen (F = 8.34), herbicide (F = 6.15) and their interaction (F = 6.56) are significant; the variety (F = 3.06) and the other interactions are not, as in Table 3 of the paper.", d22)
save_out(r22, file.path(DIR, "analysis", "StatDesign_app_output_complete_confounding_ABC.txt"))
