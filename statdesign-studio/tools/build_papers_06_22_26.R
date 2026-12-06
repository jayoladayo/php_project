# Builds the data files, saved analyses and app outputs of papers 06 (Nwankwo & Onah 2020), 22 (Khademi et al. 2013) and 26 (Jones & Nachtsheim 2009). Run from the app folder: Rscript tools/build_papers_06_22_26.R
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
D06 <- file.path(P, "06_RCBD_Bird_Stocking_Density_Nwankwo2020_AJMSS")
D22 <- file.path(P, "22_Confounded_Speed_Bump_Khademi2013_Promet")
D26 <- file.path(P, "26_SplitPlot_Steel_Corrosion_JonesNachtsheim2009_JQT")

# ---- 06: Table 1 of the paper, average weight gain of birds (6 ages = blocks x 6 stocking densities) ----
w <- matrix(c(9.07,9.07,8.54,8.32,7.99,7.92, 9.52,9.16,9.37,8.26,9.03,10.02, 10.54,10.01,9.93,9.04,9.41,11.24,
              12.18,10.96,11.03,12.41,10.52,10.19, 12.71,11.56,11.45,12.51,11.97,13.92, 13.53,13.12,11.84,12.09,13.01,11.67), 6, byrow = TRUE)
dens <- c("T1 (0.9 m2 per bird)", "T2 (0.41 m2 per bird)", "T3 (0.27 m2 per bird)", "T4 (0.25 m2 per bird)", "T5 (0.21 m2 per bird)", "T6 (0.2 m2 per bird)")
d06 <- data.frame(`Age (weeks)` = factor(rep(paste(16:21, "weeks"), each = 6), levels = paste(16:21, "weeks")),
                  `Stocking density` = factor(rep(dens, 6), levels = dens), `Weight gain (average)` = as.vector(t(w)), check.names = FALSE)
d06[[1]] <- as.character(d06[[1]]); d06[[2]] <- as.character(d06[[2]])
wcsv(d06, file.path(D06, "data", "Nwankwo2020_bird_weight_gain_36_means_Table1.csv"))
r06 <- sdsa(file.path(D06, "analysis", "Nwankwo2020_bird_stocking_density_RCBD.sdsa"), "rcbd", "Nwankwo2020_bird_stocking_density_RCBD",
  "Nwankwo & Onah (2020) – weight gain of birds at six stocking densities, RCBD with age as the block",
  "In an experiment at the University of Nigeria, Nsukka (July 2010), the average weight gain of birds was recorded at six stocking densities (T1 to T6, from 0.9 to 0.2 square metres per bird) at each of six ages (16 to 21 weeks). Treat each age as a block (one value per density in each block, 36 values). Test whether the stocking density affects the weight gain at the 5 % level.",
  list(response = "Weight gain (average)", treatment = "Stocking density", block = "Age (weeks)"),
  list(response = "weight gain", unit = "", treatment = "stocking density", block = "age"), "anova",
  "Table 9 of the paper is reproduced exactly: age (block) SS 83.43 on 5 df (MS 16.685, F 31.029, p 5.93e-10), stocking density SS 3.83 on 5 df (MS 0.765, F 1.423, p 0.25), error SS 13.44 on 25 df (MS 0.538).", d06)
save_out(r06, file.path(D06, "analysis", "StatDesign_app_output_bird_stocking_density.txt"))

# ---- 22: Table 2 of the paper, 2^4 in two day-blocks (ABCD confounded), three repeats per run, 48 values ----
bm <- data.frame(trt = c("(1)","a","b","ab","c","ac","bc","abc","d","ad","bd","abd","cd","acd","bcd","abcd"),
  sgn = c("+","-","-","+","-","+","+","-","-","+","+","-","+","-","-","+"),
  A = rep(c(-1,1), 8), B = rep(c(-1,-1,1,1), 4), C = rep(c(-1,-1,-1,-1,1,1,1,1), 2), D = rep(c(-1,1), each = 8),
  r1 = c(2.18,3.05,1.20,1.36,4.31,4.41,3.08,3.13,4.34,3.53,1.65,1.70,8.12,5.71,3.45,3.20),
  r2 = c(4.90,3.69,1.35,1.26,7.76,7.95,3.05,3.16,2.79,4.27,1.66,1.58,8.42,8.93,3.18,3.24),
  r3 = c(3.26,3.35,1.68,1.71,6.56,7.72,3.29,3.37,3.91,3.87,1.96,2.14,8.64,10.28,3.05,3.46))
d22 <- do.call(rbind, lapply(1:16, function(i) data.frame(Block = if (bm$sgn[i] == "-") "Day 1" else "Day 2", `Treatment combination` = bm$trt[i],
  A = bm$A[i], B = bm$B[i], C = bm$C[i], D = bm$D[i], Repeat = 1:3, `Time to the stop point (s)` = c(bm$r1[i], bm$r2[i], bm$r3[i]), check.names = FALSE)))
d22$Repeat <- NULL
wcsv(d22, file.path(D22, "data", "Khademi2013_speed_bump_48_runs_Table2.csv"))
LV <- c("-1", "1")
r22 <- sdsa(file.path(D22, "analysis", "Khademi2013_speed_bump_confounded_2to4.sdsa"), "confounded", "Khademi2013_speed_bump_confounded_2to4",
  "Khademi et al. (2013) – speed bump location, 2^4 in two day-blocks with ABCD confounded (three repeats)",
  "A car was driven towards a stop point over a speed bump and the time to reach the stop point (seconds) was measured at the 16 combinations of A = passengers (1 or 5), B = car speed (10 or 30 km/h), C = distance from the bump to the stop point (10 or 20 m) and D = surface inclination (0 or 7 %). The runs were done on two days (blocks) with the four-factor interaction ABCD confounded with the days (day 1: treatments with an odd number of high levels, day 2: the others); each of the 16 combinations has three repeats (48 values). Test at the 5 % level.",
  list(response = "Time to the stop point (s)", treatment = "A", factorB = "B", factorC = "C", factorD = "D", block = "Block", levels = list(treatment = LV, factorB = LV, factorC = LV, factorD = LV)),
  list(response = "time to the stop point", unit = "s", treatment = "passengers", factorB = "speed", factorC = "distance", factorD = "inclination", block = "day"), "anova",
  "ABCD is confounded with the two days, so 14 of the 15 factorial contrasts are estimable. Speed B (SS 114.2), distance C (88.2), inclination D (5.54) and BC (14.4) are the significant terms, as in Table 4 of the paper; the passengers A and the other interactions are not. The sums of squares are those of the 48 tabulated values and differ slightly from Table 4 of the paper, whose model also includes four centre points that are not tabulated.", d22)
save_out(r22, file.path(D22, "analysis", "StatDesign_app_output_speed_bump.txt"))

# ---- 26: Table 1 of the paper, corrosion of steel bars, six furnace runs (whole plots) x four coatings ----
co <- list(c(C2=73,C3=83,C1=67,C4=89), c(C1=65,C3=87,C4=86,C2=91), c(C3=147,C1=155,C2=127,C4=212), c(C4=153,C3=90,C2=100,C1=108), c(C4=150,C1=140,C3=121,C2=142), c(C1=33,C4=54,C2=8,C3=46))
tmp <- c(360, 370, 380, 380, 370, 360)
d26 <- do.call(rbind, lapply(1:6, function(i) data.frame(`Furnace run (whole plot)` = paste("Run", i), `Temperature (C)` = as.character(tmp[i]),
  Coating = names(co[[i]]), `Corrosion resistance` = as.numeric(co[[i]]), check.names = FALSE)))
wcsv(d26, file.path(D26, "data", "JonesNachtsheim2009_steel_corrosion_24_bars_Table1.csv"))
r26 <- sdsa(file.path(D26, "analysis", "JonesNachtsheim2009_steel_corrosion_split_plot.sdsa"), "split", "JonesNachtsheim2009_steel_corrosion_split_plot",
  "Jones & Nachtsheim (2009) – corrosion resistance of coated steel bars, split-plot (furnace temperature on whole plots)",
  "Four steel bars, each with a different coating (C1 to C4), were heated together in a furnace; the furnace temperature (360, 370 or 380 C) is set once per run, so the run is the whole plot and the four coatings are the split plots. Six runs were made, two at each temperature (24 bars). The response is the corrosion resistance. Test the temperature against the whole-plot error (the run to run variation) and the coating and the interaction against the split-plot error, at the 5 % level.",
  list(response = "Corrosion resistance", treatment = "Temperature (C)", factorB = "Coating", block = "Furnace run (whole plot)", wp = "Temperature (C)"),
  list(response = "corrosion resistance", unit = "", treatment = "temperature", factorB = "coating", block = "furnace run"), "anova",
  "The ANOVA of Table 11 of the paper is reproduced: whole-plot error MS 4813.2 on 3 df, split-plot error MS 124.5 on 9 df, total SS 49638.6. Temperature F = 2.75 (p = 0.21, tested against the whole-plot error), coating F = 11.48 (p = 0.0020) and temperature x coating F = 4.38 (p = 0.024).", d26)
save_out(r26, file.path(D26, "analysis", "StatDesign_app_output_steel_corrosion.txt"))
for (r in list(r06, r22, r26)) { cat("\n====", r$file, r$kind, "\n"); cat(r$out, sep = "\n") }
