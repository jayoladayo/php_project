# Builds the datasets, saved analyses and app outputs of the Case Lab (five fictional but realistic cases). The data are SIMULATED from the stated models with fixed seeds, so they can be rebuilt exactly. Run from the app folder: Rscript tools/build_cases.R
suppressMessages({ library(shiny); library(bslib); library(ggplot2) })
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = TRUE)
wr <- function(path, lines) { dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE); writeLines(lines, path, useBytes = TRUE) }
wcsv <- function(df, path) { dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE); utils::write.csv(df, path, row.names = FALSE, fileEncoding = "UTF-8") }
SAVED <- "2026-12-10 09:00"
P <- "cases"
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

# ===================== 1. Simulated data (fixed seeds) =====================
lv <- function(x, lo, hi) factor(ifelse(x < 0, lo, hi), levels = c(lo, hi))
# ---------- Case 1: reflow oven (ISE) ----------
yates <- function(k) { m <- as.matrix(expand.grid(rep(list(c(-1, 1)), k))); colnames(m) <- LETTERS[1:k]; m }
set.seed(20261102)
x <- yates(4); x <- cbind(x, E = x[, "A"] * x[, "B"] * x[, "C"] * x[, "D"]); x <- x[rep(1:16, each = 2), ]
mu <- 60 - 9 * x[, "A"] + 7 * x[, "B"] + 0.8 * x[, "C"] + 6 * x[, "D"] + 4.5 * x[, "E"] - 5 * x[, "A"] * x[, "D"] + 2.5 * x[, "B"] * x[, "E"]
c1m1 <- data.frame(Run = rep(1:16, each = 2), Lot = rep(1:2, 16),
  `Peak temperature (°C)` = lv(x[, "A"], "235", "250"), `Conveyor speed (cm/min)` = lv(x[, "B"], "60", "80"), `Soak time (s)` = lv(x[, "C"], "60", "90"),
  `Oxygen level (ppm)` = lv(x[, "D"], "500", "2000"), `Stencil thickness (µm)` = lv(x[, "E"], "100", "125"),
  `Solder defects per 10,000 joints` = round(pmax(2, mu + rnorm(32, 0, 4.5)), 1), check.names = FALSE)
c1m1 <- c1m1[order(c1m1$Run), ]
set.seed(20261103)
x <- yates(3); x <- x[rep(1:8, 2), ]
mu <- 38 - 7 * x[, "A"] + 4.5 * x[, "B"] + 5.5 * x[, "C"] - 3.5 * x[, "A"] * x[, "C"] + 1.2 * x[, "A"] * x[, "B"]
c1m2 <- data.frame(Replicate = rep(c("Lot 1", "Lot 2"), each = 8), `Peak temperature (°C)` = lv(x[, "A"], "240", "255"),
  `Conveyor speed (cm/min)` = lv(x[, "B"], "55", "70"), `Oxygen level (ppm)` = lv(x[, "C"], "300", "1500"),
  `Solder defects per 10,000 joints` = round(pmax(1, mu + rnorm(16, 0, 2.2)), 1), check.names = FALSE)
set.seed(20261104)
rec <- c("Baseline", "R1 hot and slow", "R2 R1 + thin stencil", "R3 aggressive"); eff <- c(93.0, 96.4, 97.3, 94.6)
blk <- paste("Shift", 1:6); be <- c(-1.3, 0.4, 1.1, -0.6, 0.9, -0.5)
c1m3 <- do.call(rbind, lapply(1:6, function(b) data.frame(Shift = blk[b], Recipe = rec, `First-pass yield (%)` = round(pmin(99.9, eff + be[b] + rnorm(4, 0, 0.55)), 2), check.names = FALSE)))
# ---------- Case 2: warehouse (ISE) ----------
set.seed(20261105)
pk <- paste0("Picker ", 1:5); sl <- c("06-08 h", "08-10 h", "10-12 h", "12-14 h", "14-16 h")
strat <- c("S1 Random (chaotic)", "S2 ABC velocity", "S3 Family grouping", "S4 Golden zone", "S5 Dynamic re-slotting")
dev <- c("Manual cart", "Two-tier cart", "Pick-to-light", "Voice-guided tote", "AGV tote")
pe <- c(-2.6, -1.2, 0.3, 1.4, 2.1); se <- c(0, 0.4, 1.1, 1.9, 3.0); ste <- c(0, -3.4, -2.1, -4.2, -4.6); de <- c(2.3, 0.5, -1.6, -1.0, -0.2)
g <- expand.grid(i = 0:4, j = 0:4); g$L <- (g$i + g$j) %% 5; g$G <- (g$i + 2 * g$j) %% 5
y <- 31 + pe[g$i + 1] + se[g$j + 1] + ste[g$L + 1] + de[g$G + 1] + rnorm(25, 0, 0.7)
c2 <- data.frame(Picker = pk[g$i + 1], `Time slot` = sl[g$j + 1], `Slotting strategy` = strat[g$L + 1], `Picking device` = dev[g$G + 1], `Pick time per order line (s)` = round(y, 2), check.names = FALSE)
c2 <- c2[order(c2$Picker, c2$`Time slot`), ]
set.seed(20261106)
c2m3 <- data.frame(Group = rep(c("Before: random slotting", "After: dynamic re-slotting"), each = 60),
  `Pick time per order line (s)` = round(c(rlnorm(60, log(31.5), 0.30), rlnorm(60, log(27.3), 0.30)), 2), check.names = FALSE)
# ---------- Case 3: tool wear (ISE) ----------
set.seed(20261107)
tmp <- c(15, 25, 35); coat <- c("Uncoated carbide", "TiN", "TiAlN", "AlCrN")
te <- c(-4, 6, -2); ce <- c(0, 6, 11, 9); ie <- rbind(c(0, 0, -1, 1), c(0, 0, 3, -1), c(0, 0, -2, -5))
rows <- list(); b <- 0
for (t in 1:3) for (r in 1:3) { b <- b + 1; wp <- rnorm(1, 0, 4.2)
  for (c in 1:4) rows[[length(rows) + 1]] <- data.frame(Batch = paste0("Batch ", b), `Coolant temperature (°C)` = as.character(tmp[t]), `Insert coating` = coat[c],
    `Tool life (min)` = round(40 + te[t] + ce[c] + ie[t, c] + wp + rnorm(1, 0, 1.6), 1), check.names = FALSE) }
c3m1 <- do.call(rbind, rows)
set.seed(20261108)
x <- yates(3); xx <- x[rep(1:8, 2), ]; sgn <- xx[, "A"] * xx[, "B"] * xx[, "C"]
repl <- rep(c("Replicate 1", "Replicate 2"), each = 8); be <- c(`Replicate 1 Day 1` = 3.2, `Replicate 1 Day 2` = -3.2, `Replicate 2 Day 1` = -1.5, `Replicate 2 Day 2` = 1.5)
bl <- paste(repl, ifelse(sgn < 0, "Day 1", "Day 2"))
mu <- 120 + 22 * xx[, "A"] + 15 * xx[, "B"] + 4 * xx[, "C"] + 9 * xx[, "A"] * xx[, "B"] + be[bl]
c3m2 <- data.frame(Block = bl, `Cutting speed (m/min)` = lv(xx[, "A"], "180", "240"), `Feed (mm/rev)` = lv(xx[, "B"], "0.10", "0.20"), `Depth of cut (mm)` = lv(xx[, "C"], "0.5", "1.0"),
  `Flank wear VB (µm)` = round(mu + rnorm(16, 0, 3.5), 1), check.names = FALSE)
c3m2 <- c3m2[order(c3m2$Block), ]
set.seed(20261109)
c3m3 <- data.frame(`Sample` = 1:25, `Surface roughness Ra (µm)` = round(rnorm(25, 0.82, 0.108), 3), check.names = FALSE)
# ---------- Case 4: potency (Statistics) ----------
set.seed(20261110)
v <- rnorm(24, 99.0, 2.2); v[17] <- 90.4
c4m1 <- data.frame(Vial = 1:24, `Potency (% of label claim)` = round(v, 1), check.names = FALSE)
set.seed(20261111)
ln <- LETTERS[1:5]; mu <- c(99.8, 100.4, 98.7, 101.0, 97.6); sdv <- c(1.0, 1.1, 1.4, 1.2, 4.6)
c4m2 <- data.frame(`Production line` = rep(paste("Line", ln), each = 10), Batch = rep(1:10, 5), `Potency (% of label claim)` = round(unlist(lapply(1:5, function(i) rnorm(10, mu[i], sdv[i]))), 1), check.names = FALSE)
set.seed(20261112)
mth <- c("Gravimetric", "Volumetric", "Serial dilution", "Automated liquid handler"); me <- c(100.0, 99.4, 98.1, 100.2); ae <- c(-1.2, 0.6, 1.3, -0.4, 0.9, -1.2)
c4m3 <- do.call(rbind, lapply(1:6, function(a) data.frame(Analyst = paste("Analyst", a), `Preparation method` = mth, `Potency (% of label claim)` = round(me + ae[a] + rnorm(4, 0, 0.45), 2), check.names = FALSE)))
# ---------- Case 5: drought trial (Statistics) ----------
set.seed(20261113)
va <- c("V1 Local landrace", "V2 Improved", "V3 Drought-tolerant"); ir <- c("Full irrigation", "Deficit (50 %)")
cell <- rbind(c(3.4, 1.9), c(5.6, 3.0), c(5.0, 4.1)); bg <- c(-0.35, -0.10, 0.15, 0.30)
rows <- list(); for (b in 1:4) for (v in 1:3) for (i in 1:2) rows[[length(rows) + 1]] <- data.frame(Block = paste("Block", b), Variety = va[v], Irrigation = ir[i],
  `Grain yield (t/ha)` = round(cell[v, i] + bg[b] + rnorm(1, 0, 0.28), 2), check.names = FALSE)
c5m1 <- do.call(rbind, rows)
set.seed(20261114)
pg <- c("Control (no herbicide)", "Pre-emergence only", "Post-emergence only", "Pre + post", "Mechanical weeding"); mw <- c(48, 22, 18, 7, 30)
cnt <- unlist(lapply(1:5, function(i) rnbinom(6, mu = mw[i], size = 6)))
c5m2 <- data.frame(`Weed programme` = rep(pg, each = 6), Plot = rep(1:6, 5), `Weeds per m2` = cnt, `sqrt(weeds per m2 + 0.5)` = round(sqrt(cnt + 0.5), 3), check.names = FALSE)
set.seed(20261115)
base <- rnorm(12, 41, 3.5); c5m3 <- data.frame(Plot = rep(1:12, 2), Irrigation = rep(ir, each = 12),
  `Chlorophyll (SPAD)` = round(c(base, base - 4.2 + rnorm(12, 0, 2.6)), 1), check.names = FALSE)

# Rows are listed in the order the runs were made (a random order), so the independence check on the residuals is meaningful.
shuf <- function(df, seed) { set.seed(seed); df <- df[sample(nrow(df)), , drop = FALSE]; rownames(df) <- NULL; df }
c1m1 <- shuf(c1m1, 301); c1m2 <- shuf(c1m2, 302); c1m3 <- shuf(c1m3, 303); c2 <- shuf(c2, 304); c2m3 <- shuf(c2m3, 305)
c3m2 <- shuf(c3m2, 306); c4m2 <- shuf(c4m2, 307); c4m3 <- shuf(c4m3, 308); c5m1 <- shuf(c5m1, 309); c5m2 <- shuf(c5m2, 310)

# ===================== 2. Files and saved analyses =====================
CS <- function(id, ...) file.path(P, id, ...)
OUT <- function(id, name, r) save_out(r, CS(id, "analysis", name))
S2 <- c("-1", "1")

# ---- Case 1: reflow oven (ISE) ----
id <- "c1_reflow"
wcsv(c1m1, CS(id, "data", "m1_screening_2to5minus1_32_lots.csv"))
r <- sdsa(CS(id, "analysis", "m1_screening_2to5minus1.sdsa"), "frac", "case1_m1", "Reflow oven: screening five factors in a 2^(5-1) fraction",
  "Solder-bridge defects at a contract electronics manufacturer must fall from about 60 to below 30 per 10,000 joints. Five oven and stencil factors are screened in a half fraction (16 runs, E = ABCD, resolution V) with two production lots per run (32 lots): A peak temperature (235 or 250 °C), B conveyor speed (60 or 80 cm/min), C soak time (60 or 90 s), D oxygen level (500 or 2000 ppm) and E stencil thickness (100 or 125 µm). The response is the number of solder defects per 10,000 joints (fewer is better). Identify the aliases, decide which main effects and two-factor interactions are active at α = 0.05, and name the factors worth carrying into the next experiment.",
  list(response = "Solder defects per 10,000 joints", treatment = "Peak temperature (°C)", factorB = "Conveyor speed (cm/min)", factorC = "Soak time (s)", factorD = "Oxygen level (ppm)", factorE = "Stencil thickness (µm)",
       levels = list(treatment = c("235", "250"), factorB = c("60", "80"), factorC = c("60", "90"), factorD = c("500", "2000"), factorE = c("100", "125"))),
  list(response = "defects", unit = "per 10,000 joints", treatment = "peak temperature", factorB = "conveyor speed", factorC = "soak time", factorD = "oxygen level", factorE = "stencil thickness"), "anova",
  "Resolution V: main effects are aliased with four-factor interactions and two-factor interactions with three-factor interactions, so every main effect and two-factor interaction can be read directly. The two lots per run give pure error (16 df).", c1m1[-(1:2)])
OUT(id, "StatDesign_app_output_m1.txt", r)
wcsv(c1m2, CS(id, "data", "m2_optimisation_2cubed_16_lots.csv"))
r <- sdsa(CS(id, "analysis", "m2_optimisation_2cubed.sdsa"), "twok", "case1_m2", "Reflow oven: optimising the vital three in a replicated 2^3",
  "The screening pointed at peak temperature (A), conveyor speed (B) and oxygen level (C). A new replicated 2^3 factorial is run in a narrower window: A 240 or 255 °C, B 55 or 70 cm/min, C 300 or 1500 ppm of oxygen, two production lots per combination (16 lots in total). The response is again solder defects per 10,000 joints. Estimate every main effect and interaction, say which are significant at α = 0.05, and explain what the significant interaction means for the choice of the final setting.",
  list(response = "Solder defects per 10,000 joints", treatment = "Peak temperature (°C)", factorB = "Conveyor speed (cm/min)", factorC = "Oxygen level (ppm)", levels = list(treatment = c("240", "255"), factorB = c("55", "70"), factorC = c("300", "1500"))),
  list(response = "defects", unit = "per 10,000 joints", treatment = "peak temperature", factorB = "conveyor speed", factorC = "oxygen level"), "anova",
  "A replicated 2^3: the two lots per combination give 8 df of pure error, so all seven effects are tested.", c1m2[-1])
OUT(id, "StatDesign_app_output_m2.txt", r)
wcsv(c1m3, CS(id, "data", "m3_confirmation_rcbd_24_lots.csv"))
r <- sdsa(CS(id, "analysis", "m3_confirmation_rcbd.sdsa"), "rcbd", "case1_m3", "Reflow oven: confirming four recipes across six shifts",
  "Four oven recipes are confirmed on the line: the current Baseline, R1 (hot and slow), R2 (R1 with a thinner stencil) and R3 (a more aggressive profile). Because shifts differ in board mix and ambient humidity, each of six shifts runs every recipe once, in random order (24 lots, a randomized complete block design with the shift as the block). The response is the first-pass yield (%), larger is better. Test the recipes at α = 0.05, compare them in pairs with a method that controls the family-wise error, and recommend one recipe.",
  list(response = "First-pass yield (%)", treatment = "Recipe", block = "Shift"), list(response = "first-pass yield", unit = "%", treatment = "recipe", block = "shift"), "anova",
  "Shifts remove a large block effect (the blocking was worth it); R2 has the highest yield, and the aggressive R3 is not better than R1.", c1m3[c("Shift", "Recipe", "First-pass yield (%)")][, c("Recipe", "Shift", "First-pass yield (%)")])
OUT(id, "StatDesign_app_output_m3.txt", r)

# ---- Case 2: warehouse (ISE) ----
id <- "c2_pickpath"
wcsv(c2, CS(id, "data", "m1_m2_latin_graeco_25_shifts.csv"))
r <- sdsa(CS(id, "analysis", "m1_latin_square.sdsa"), "lsd", "case2_m1", "Warehouse: five slotting strategies in a 5 x 5 Latin square",
  "An e-commerce fulfilment centre compares five slotting strategies (S1 random, S2 ABC velocity, S3 family grouping, S4 golden zone, S5 dynamic re-slotting). Pickers differ in speed and the pick time drifts through the shift, so the experiment is a 5 × 5 Latin square: five pickers (rows) and five time slots (columns), each strategy appearing once in every row and every column (25 shifts). The response is the mean pick time per order line (seconds, smaller is better). Analyse it at α = 0.05 as a Latin square, ignoring the picking device, and note how large the error is.",
  list(response = "Pick time per order line (s)", treatment = "Slotting strategy", row = "Picker", column = "Time slot"),
  list(response = "pick time", unit = "s", treatment = "slotting strategy", row = "picker", column = "time slot"), "anova",
  "Two sources of nuisance variation are removed by the square, but the picking device (which the pickers used) is still in the error: the error mean square is large and the strategy effect is only just significant.", c2[c("Picker", "Time slot", "Slotting strategy", "Pick time per order line (s)")])
OUT(id, "StatDesign_app_output_m1.txt", r)
r <- sdsa(CS(id, "analysis", "m2_graeco_latin_square.sdsa"), "glsd", "case2_m2", "Warehouse: the same 25 shifts with the picking device as a Greek-letter factor",
  "The planner reveals that the five picking devices (manual cart, two-tier cart, pick-to-light, voice-guided tote, AGV tote) were allocated to the 25 shifts in a pattern orthogonal to the pickers, the time slots and the strategies, so the experiment is in fact a 5 × 5 Graeco-Latin square. Re-analyse the same 25 pick times with the device as the Greek letter at α = 0.05, compare the error with the Latin square analysis, and say what the strategy conclusion becomes.",
  list(response = "Pick time per order line (s)", treatment = "Slotting strategy", row = "Picker", column = "Time slot", greek = "Picking device"),
  list(response = "pick time", unit = "s", treatment = "slotting strategy", row = "picker", column = "time slot", greek = "picking device"), "anova",
  "A fourth blocking factor takes the device variation out of the error: its df drop from 12 to 8, but the error mean square falls about ten-fold and every factor becomes clearly significant.", c2)
OUT(id, "StatDesign_app_output_m2.txt", r)
wcsv(c2m3, CS(id, "data", "m3_pilot_two_samples_120_order_batches.csv"))
r <- sdsa(CS(id, "analysis", "m3_pilot_two_samples.sdsa"), "two", "case2_m3", "Warehouse: pilot of dynamic re-slotting against random slotting",
  "Before the roll-out, dynamic re-slotting (S5) is piloted for a month. The pick time per order line of 60 order batches under the old random slotting and of 60 order batches under dynamic re-slotting are recorded (120 values, independent batches). The times are right-skewed. Test at α = 0.05 whether the pick time is lower under dynamic re-slotting, checking the assumptions of the t-test first and moving to the rank test if they fail.",
  list(response = "Pick time per order line (s)", treatment = "Group"), list(response = "pick time", unit = "s", treatment = "slotting"), "mw",
  "Pick times are right-skewed, so normality fails and the Mann-Whitney test is the safer decision; the Welch t-test agrees here.", c2m3, settings = list(alt = "two.sided"))
OUT(id, "StatDesign_app_output_m3.txt", r)

# ---- Case 3: tool wear (ISE) ----
id <- "c3_toolwear"
wcsv(c3m1, CS(id, "data", "m1_split_plot_36_inserts.csv"))
r <- sdsa(CS(id, "analysis", "m1_split_plot.sdsa"), "split", "case3_m1", "Tool wear: coolant temperature on whole plots, insert coating on subplots",
  "In a machining cell the coolant sump temperature (15, 25 or 35 °C) can be changed only by draining and refilling the sump, so it is set once per production batch. Each of nine batches (three per temperature) then machines four inserts, one of each coating (uncoated carbide, TiN, TiAlN, AlCrN), in random order: 36 inserts. The response is the tool life in minutes (larger is better). The batch is the whole plot (coolant temperature is the whole-plot factor) and the insert is the subplot. Test the temperature against the whole-plot error and the coating and the interaction against the subplot error, at α = 0.05.",
  list(response = "Tool life (min)", treatment = "Coolant temperature (°C)", factorB = "Insert coating", block = "Batch", wp = "Coolant temperature (°C)"),
  list(response = "tool life", unit = "min", treatment = "coolant temperature", factorB = "insert coating", block = "batch"), "anova",
  "Two error terms: batches (6 df) for the temperature and inserts within batches (18 df) for the coating and the interaction. The coating is overwhelming, the interaction is real, and the temperature main effect is not significant against the large batch-to-batch variation.", c3m1)
OUT(id, "StatDesign_app_output_m1.txt", r)
wcsv(c3m2, CS(id, "data", "m2_confounded_2cubed_16_runs.csv"))
r <- sdsa(CS(id, "analysis", "m2_confounded_2cubed.sdsa"), "confounded", "case3_m2", "Tool wear: a 2^3 in two-day blocks with ABC confounded, twice",
  "Only four runs fit in a day, so a 2^3 factorial on cutting speed (A: 180 or 240 m/min), feed (B: 0.10 or 0.20 mm/rev) and depth of cut (C: 0.5 or 1.0 mm) is split into two blocks of four runs, with the three-factor interaction ABC confounded with the days. The whole experiment is repeated (two replicates, four day-blocks, 16 runs, the same confounding in both). The response is the flank wear VB (µm, smaller is better) after ten minutes. Analyse it with the days as blocks at α = 0.05 and state which effect is lost.",
  list(response = "Flank wear VB (µm)", treatment = "Cutting speed (m/min)", factorB = "Feed (mm/rev)", factorC = "Depth of cut (mm)", block = "Block",
       levels = list(treatment = c("180", "240"), factorB = c("0.10", "0.20"), factorC = c("0.5", "1.0"))),
  list(response = "flank wear", unit = "µm", treatment = "cutting speed", factorB = "feed", factorC = "depth of cut", block = "day"), "anova",
  "ABC is confounded with the day blocks in both replicates (complete confounding): six of the seven effects are estimable, ABC is not. Speed, feed, depth and the speed x feed interaction are significant.", c3m2)
OUT(id, "StatDesign_app_output_m2.txt", r)
wcsv(c3m3, CS(id, "data", "m3_surface_roughness_25_parts.csv"))
r <- sdsa(CS(id, "analysis", "m3_variance_one_sample.sdsa"), "one", "case3_m3", "Tool wear: is the surface roughness of the new process within its variance target?",
  "The quality department claims that the new tool-and-coolant combination is capable: the standard deviation of the surface roughness Ra must not exceed 0.15 µm, that is a variance of at most 0.0225 µm². Twenty-five parts are measured. Test at α = 0.05 whether the variance is below 0.0225 µm² (the claim to be supported is the alternative), assuming the roughness is normal, and give a 95 % confidence interval for the standard deviation.",
  list(response = "Surface roughness Ra (µm)"), list(response = "roughness", unit = "µm"), "chisq", "The chi-square test on the variance: the claim is the alternative, so a non-significant result means the data do not prove capability.", c3m3[-1],
  settings = list(var0 = 0.0225, alt = "less"), target = "variance")
OUT(id, "StatDesign_app_output_m3.txt", r)

# ---- Case 4: potency (Statistics) ----
id <- "c4_potency"
wcsv(c4m1, CS(id, "data", "m1_label_claim_24_vials.csv"))
r <- sdsa(CS(id, "analysis", "m1_one_sample.sdsa"), "one", "case4_m1", "Potency detective: does the batch meet its label claim?",
  "A tablet batch is labelled at 100 % of label claim. A quality-control laboratory assays 24 randomly drawn vials. Test at α = 0.05 whether the mean potency differs from 100 %. Check the normality assumption (note the lowest vial), compare the t-test with the Wilcoxon signed-rank test, and decide whether one low vial changes the conclusion.",
  list(response = "Potency (% of label claim)"), list(response = "potency", unit = "% of label claim"), "t", "Vial 17 is a low outlier but the conclusion does not depend on it: the batch mean is below the label claim.", c4m1[-1], settings = list(mu0 = 100, alt = "two.sided"))
OUT(id, "StatDesign_app_output_m1.txt", r)
wcsv(c4m2, CS(id, "data", "m2_five_lines_50_batches.csv"))
r <- sdsa(CS(id, "analysis", "m2_crd_five_lines.sdsa"), "crd", "case4_m2", "Potency detective: five production lines, unequal variances",
  "The same product is made on five production lines (A to E); ten batches per line are assayed (50 values, completely randomized). Compare the mean potency of the lines at α = 0.05. Check the assumptions of the one-way ANOVA first; if the variances differ, use Welch's ANOVA, and compare the result with the Kruskal-Wallis test. Then identify which lines differ with a post-hoc method that suits unequal variances.",
  list(response = "Potency (% of label claim)", treatment = "Production line"), list(response = "potency", unit = "% of label claim", treatment = "production line"), "welch",
  "Line E is far more variable than the others (and its mean is lower): equal variances fail, so the plain ANOVA is not trustworthy. The Welch ANOVA and the Kruskal-Wallis test are the proper tools.", c4m2[-2], ph = "tukey")
OUT(id, "StatDesign_app_output_m2.txt", r)
wcsv(c4m3, CS(id, "data", "m3_interlab_rcbd_24_assays.csv"))
r <- sdsa(CS(id, "analysis", "m3_rcbd_analysts.sdsa"), "rcbd", "case4_m3", "Potency detective: four standard-preparation methods compared across six analysts",
  "Four ways of preparing the reference standard (gravimetric, volumetric, serial dilution, automated liquid handler) are compared. Because analysts differ systematically, each of six analysts prepares and assays the same lot with every method once, in random order (24 assays; a randomized complete block design with the analyst as the block). The response is the measured potency (% of label claim). Test the methods at α = 0.05, quantify how much the analysts matter, and decide which methods are interchangeable.",
  list(response = "Potency (% of label claim)", treatment = "Preparation method", block = "Analyst"), list(response = "potency", unit = "% of label claim", treatment = "preparation method", block = "analyst"), "anova",
  "The analyst block accounts for most of the variation; after removing it the methods differ clearly, with serial dilution reading low.", c4m3[c("Preparation method", "Analyst", "Potency (% of label claim)")])
OUT(id, "StatDesign_app_output_m3.txt", r)

# ---- Case 5: drought (Statistics) ----
id <- "c5_drought"
wcsv(c5m1, CS(id, "data", "m1_factorial_rcbd_24_plots.csv"))
r <- sdsa(CS(id, "analysis", "m1_factorial_rcbd.sdsa"), "fact", "case5_m1", "Drought trial: variety x irrigation in four blocks",
  "A plant-breeding station evaluates three maize varieties (V1 local landrace, V2 improved, V3 drought-tolerant) under full irrigation and under a deficit regime (50 % of the full water), in a factorial arrangement within four blocks along a fertility gradient (24 plots, a randomized complete block design). The response is the grain yield (t/ha). Test the variety, the irrigation and the interaction at α = 0.05, and explain what the interaction means for variety recommendation.",
  list(response = "Grain yield (t/ha)", treatment = "Variety", factorB = "Irrigation", block = "Block"), list(response = "grain yield", unit = "t/ha", treatment = "variety", factorB = "irrigation", block = "block"), "anova",
  "Every term is significant, and the interaction is the story: the improved variety wins under full irrigation, but the drought-tolerant variety loses far less under deficit.", c5m1)
OUT(id, "StatDesign_app_output_m1.txt", r)
wcsv(c5m2, CS(id, "data", "m2_weed_counts_30_plots.csv"))
wc <- c5m2[c("Weed programme", "Plot", "Weeds per m2")]; ws <- c5m2[c("Weed programme", "Plot", "sqrt(weeds per m2 + 0.5)")]
r <- sdsa(CS(id, "analysis", "m2_weed_counts_raw.sdsa"), "crd", "case5_m2_raw", "Drought trial: weed counts under five programmes (raw counts)",
  "Weeds per square metre are counted in 30 plots under five weed-control programmes (control, pre-emergence only, post-emergence only, pre + post, mechanical weeding; six plots each, completely randomized). Counts are small integers whose spread grows with their mean. Analyse the raw counts at α = 0.05, check the assumptions, and compare the conclusion with the Kruskal-Wallis test.",
  list(response = "Weeds per m2", treatment = "Weed programme"), list(response = "weeds", unit = "per m2", treatment = "weed programme"), "anova",
  "Equal variances fail for the raw counts: the standard deviation grows with the mean.", wc)
OUT(id, "StatDesign_app_output_m2_raw.txt", r)
r <- sdsa(CS(id, "analysis", "m2_weed_counts_sqrt.sdsa"), "crd", "case5_m2_sqrt", "Drought trial: weed counts under five programmes (square-root transform)",
  "The same 30 weed counts are transformed with the variance-stabilising square root, sqrt(count + 0.5), the classical choice for counts. Repeat the analysis at α = 0.05 on the transformed values, check the assumptions again, and say what changes.",
  list(response = "sqrt(weeds per m2 + 0.5)", treatment = "Weed programme"), list(response = "square root of weeds", unit = "", treatment = "weed programme"), "anova",
  "After the square-root transform the variances are stable and the ANOVA assumptions hold; the programmes differ.", ws)
OUT(id, "StatDesign_app_output_m2_sqrt.txt", r)
wcsv(c5m3, CS(id, "data", "m3_chlorophyll_paired_24_readings.csv"))
r <- sdsa(CS(id, "analysis", "m3_paired_chlorophyll.sdsa"), "two", "case5_m3", "Drought trial: chlorophyll of the same plots under full and deficit irrigation (paired)",
  "At flowering, the chlorophyll content (SPAD reading) of the drought-tolerant variety is measured on 12 plots under full irrigation and, after the deficit treatment, on the same 12 plots (24 readings in 12 pairs). The plots differ a lot among themselves, so the analysis must use the pairing. Test at α = 0.05 whether the deficit lowers the chlorophyll content, checking the normality of the 12 differences, and compare with the Wilcoxon signed-rank test.",
  list(response = "Chlorophyll (SPAD)", treatment = "Irrigation", block = "Plot"), list(response = "chlorophyll", unit = "SPAD", treatment = "irrigation", block = "plot"), "paired",
  "Pairing removes the plot-to-plot variation: the paired t-test and the signed-rank test agree that the deficit lowers chlorophyll by about four SPAD units.", c5m3, settings = list(alt = "two.sided"))
OUT(id, "StatDesign_app_output_m3.txt", r)
cat("done\n")
