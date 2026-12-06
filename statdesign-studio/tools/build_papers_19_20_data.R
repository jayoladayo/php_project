# Builds the data file, the saved analysis and the app output of paper 19 (Karevan 2018) and paper 20 (Dornelles et al. 2021). Run from the app folder: Rscript tools/build_papers_19_20_data.R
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
DIR <- file.path(P, "19_2k_Maintenance_Internet_Sustainability_Karevan2018_JMPM")

# ---- Table 1 of the paper: counts of maintenance activities in the last two months (4 experts x 8 settings) ----
t1 <- list(A1 = list(B1C1 = c(15, 16, 16, 19), B1C2 = c(7, 9, 6, 10), B2C1 = c(9, 10, 9, 11), B2C2 = c(3, 2, 4, 4)),
           A2 = list(B1C1 = c(15, 16, 14, 17), B1C2 = c(4, 7, 7, 9), B2C1 = c(8, 9, 11, 8), B2C2 = c(3, 2, 3, 4)))
rows <- list()
for (a in c("A1", "A2")) for (b in c("B1", "B2")) for (cc in c("C1", "C2")) for (e in 1:4)
  rows[[length(rows) + 1]] <- data.frame(Expert = e, `Bulkhead (A)` = c(A1 = "Bulkhead 1", A2 = "Bulkhead 2")[[a]], `Splitter (B)` = c(B1 = "Splitter 1", B2 = "Splitter 2")[[b]],
                                         `Snipping (C)` = c(C1 = "Snip 1", C2 = "Snip 2")[[cc]], `Maintenance activities (count)` = t1[[a]][[paste0(b, cc)]][e], check.names = FALSE)
d26 <- do.call(rbind, rows)
wcsv(d26, file.path(DIR, "data", "Karevan2018_maintenance_activities_32_counts_Table1.csv"))
r26 <- sdsa(file.path(DIR, "analysis", "Karevan2018_maintenance_activities_2cubed.sdsa"), "twok", "Karevan2018_maintenance_activities_2cubed",
  "Karevan (2018) – maintenance activities and internet sustainability, replicated 2^3",
  "At an Iranian internet service provider (Saba net), four experts reported the number of maintenance activities in the last two months at each of the eight combinations of bulkhead model (A: 1 or 2), splitter model (B: 1 or 2) and snipping method (C: 1 or 2); the four experts are the four repeats of every combination (32 counts). The repeats give 24 df of error. Test at the 5 % level.",
  list(response = "Maintenance activities (count)", treatment = "Bulkhead (A)", factorB = "Splitter (B)", factorC = "Snipping (C)",
       levels = list(treatment = c("Bulkhead 1", "Bulkhead 2"), factorB = c("Splitter 1", "Splitter 2"), factorC = c("Snip 1", "Snip 2"))),
  list(response = "maintenance activities", unit = "count", treatment = "bulkhead", factorB = "splitter", factorC = "snipping method"), "anova",
  "The eight cell sums are 66, 62, 39, 36, 32, 27, 13, 12 (Table 2). The ANOVA reproduces Table 3: SS A = 5.28125, B = 236.5312, C = 442.5312, AB = 0.78125, AC = 0.03125, BC = 11.28125, ABC = 0.28125, error 50.25 on 24 df (MS 2.09375), total 746.9687; F = 2.52, 112.97, 211.36, 0.37, 0.015, 5.39, 0.13. The splitter, the snipping method and their interaction are significant.",
  d26[c("Bulkhead (A)", "Splitter (B)", "Snipping (C)", "Maintenance activities (count)")])
save_out(r26, file.path(DIR, "analysis", "StatDesign_app_output_maintenance_activities.txt"))

# ============ 24 Dornelles et al. (2021): shaft shape error, 2^3 in two blocks ============
DIR24 <- file.path(P, "20_2k_Shaft_Machining_Shape_Error_Dornelles2021_IEOM")
fe <- rep(c(10, 30), 4); dc <- rep(c(30, 30, 50, 50), 2); rr <- rep(c(1, 1, 1, 1, 3, 3, 3, 3))
d24 <- data.frame(`Standard order` = c(6, 8, 1, 2, 5, 3, 4, 7, 2, 3, 7, 6, 8, 1, 4, 5), `Trial order` = 1:16, Block = rep(c(1, 2), each = 8),
                  `Feed rate (mm/min)` = rep(c(10, 30, 10, 30, 10, 30, 10, 30), 2), `Depth of cut (µm)` = rep(c(30, 30, 50, 50, 30, 30, 50, 50), 2), `Tool tip radius (mm)` = rep(c(1, 1, 1, 1, 3, 3, 3, 3), 2),
                  `Shaft shape error (µm)` = c(15, 19, 21, 23, 15, 18, 22, 22, 17, 20, 23, 24, 17, 19, 24, 22), check.names = FALSE)
wcsv(d24, file.path(DIR24, "data", "Dornelles2021_shaft_shape_error_16_shafts_Table2.csv"))
r24 <- sdsa(file.path(DIR24, "analysis", "Dornelles2021_shaft_shape_error_2cubed_blocks.sdsa"), "twok", "Dornelles2021_shaft_shape_error_2cubed_blocks",
  "Dornelles, Rodrigues da Silva & Lerman (2021) – shaft shape error, 2^3 factorial in two blocks",
  "Steel shafts were turned on a CNC lathe at the eight combinations of feed rate (10 or 30 mm/min), depth of cut (30 or 50 µm) and tool tip radius (1 or 3 mm), twice, in two blocks (the two days); 16 shafts. The response is the shaft shape error (µm). The ANOVA has the block effect, the three main effects, the three two-factor interactions and the three-factor interaction, with 7 df of error. Test at the 5 % level.",
  list(response = "Shaft shape error (µm)", treatment = "Feed rate (mm/min)", factorB = "Depth of cut (µm)", factorC = "Tool tip radius (mm)", block = "Block",
       levels = list(treatment = c("10", "30"), factorB = c("30", "50"), factorC = c("1", "3"))),
  list(response = "shaft shape error", unit = "µm", treatment = "feed rate", factorB = "depth of cut", factorC = "tool tip radius", block = "day"), "anova",
  "The ANOVA reproduces Table 3 of the paper: blocks SS 7.5625 (F = 27.32), feed rate 10.5625 (F = 38.16), depth of cut 105.0625 (F = 379.58), radius 0.5625 (F = 2.03, p = 0.197), feed × depth 7.5625 (F = 27.32, p = 0.001), feed × radius 3.0625 (F = 11.06, p = 0.013), depth × radius 0.0625, feed × depth × radius 0.5625, error 1.9375 on 7 df (MS 0.277), total 136.9375.",
  d24[c("Block", "Feed rate (mm/min)", "Depth of cut (µm)", "Tool tip radius (mm)", "Shaft shape error (µm)")])
save_out(r24, file.path(DIR24, "analysis", "StatDesign_app_output_shaft_shape_error.txt"))
