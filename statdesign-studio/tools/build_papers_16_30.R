# Builds the replication packs of papers 16 to 30 (the practice catalog, DOE_Practice_Catalog) in papers/ (paper 25 is not in the
# pack: its Dryad workbook could not be downloaded): the labelled data (CSV), the saved analyses (.sdsa, made with the app's own
# engine), the app's text output, the independent base-R check and its printed output, the link file and the README.
# Run from the app folder after putting the raw files in $PAPER_RAW (the CSVs of the practice pack plus the agridat CSVs):
#   PAPER_RAW=/path/to/raw Rscript tools/build_papers_16_30.R
suppressMessages({ library(shiny); library(bslib); library(ggplot2) })
invisible(Sys.setlocale("LC_ALL", "C.UTF-8"))
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f, local = TRUE)
RAW <- Sys.getenv("PAPER_RAW", "../practice_raw")
rd <- function(f) utils::read.csv(file.path(RAW, f), na.strings = character(0), stringsAsFactors = FALSE, check.names = FALSE)
wr <- function(path, lines) { dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE); writeLines(lines, path, useBytes = TRUE) }
wcsv <- function(df, path) { dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE); utils::write.csv(df, path, row.names = FALSE, fileEncoding = "UTF-8") }
SAVED <- "2026-12-06 12:00"
P <- "papers"
LV <- c("-1", "1")   # the two levels of a coded factor, low first

# ---------- the saved analyses (same construction as tools/build_papers_10_15.R) ----------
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
cp_src <- function(file, dir, new = file) { invisible(0); dir.create(file.path(dir, "source_supplement"), recursive = TRUE, showWarnings = FALSE); invisible(file.copy(file.path(RAW, file), file.path(dir, "source_supplement", new), overwrite = TRUE)) }

dirs <- c(p16 = "16_Confounded_Lentil_Dry_Weight_Dabdoub2011_IJSS", p17 = "17_Fractional_Blocked_Augmentation_Rios2021_EngReports", p18 = "18_Fractional_Cast_Iron_Torque_Meylan2018_Lubricants",
          p19 = "19_Fractional_CNC_Spinning_Thinning_AbdAlrazzaq2018_JMMP", p20 = "20_Fractional_Sugarcane_Manuring_Chinloy1953_JAgricSci", p21 = "21_GraecoLatin_Alumina_Film_Loss_Shuyi2002_Benelux",
          p22 = "22_GraecoLatin_Cordierite_Ceramics_Huang2025_Materials", p23 = "23_LatinSquare_Potato_Potash_EdenFisher1929_JAgricSci", p24 = "24_LatinSquare_Wireworms_Cochran1940_AnnMathStat",
          p26 = "26_RCBD_Groundnut_Plot_Swap_Ryder1981_ExpAgric", p27 = "27_RCBD_Wheat_Serpentine_Gilmour1997_JABES", p28 = "28_2k_Printed_ABS_Patches_Chadha2022_JMMP",
          p29 = "29_Factorial_Turnip_Density_Spacing_PiephoEdmondson2018_JAC", p30 = "30_SplitPlot_Oats_Yates1935_JRSSsupp")
for (d in dirs) unlink(file.path(P, d), recursive = TRUE)
D <- function(k) file.path(P, dirs[[k]])
R <- list()   # the results, for the console summary

# ============ 16 Dabdoub: confounding in a 2^3 in blocks of four (complete and partial) ============
lent <- function(f) { x <- rd(f); data.frame(Replicate = x$replicate, Block = paste(x$replicate, x$block_within_replicate), `Treatment combination` = x$treatment, A = x$A, B = x$B, C = x$C,
                                             `Dry weight (mg per 10 plants)` = x[[7]], check.names = FALSE) }
d16c <- lent("16_lentil_complete_confounding.csv"); d16p <- lent("16_lentil_partial_confounding.csv")
wcsv(d16c, file.path(D("p16"), "data", "Dabdoub2011_lentil_complete_confounding_7_replicates.csv")); wcsv(d16p, file.path(D("p16"), "data", "Dabdoub2011_lentil_partial_confounding_7_replicates.csv"))
cp_src("16_lentil_complete_confounding.csv", D("p16")); cp_src("16_lentil_partial_confounding.csv", D("p16"))
r16 <- list(
 c = sdsa(file.path(D("p16"), "analysis", "Dabdoub2011_lentil_complete_confounding.sdsa"), "confounded", "Dabdoub2011_lentil_complete_confounding",
  "Dabdoub (2011) – lentil dry weight, 2^3 in 14 blocks of four, ABC confounded in every replicate (complete confounding)",
  "A 2^3 factorial (factors A, B and C at two levels) was run in seven replicates. Each replicate is split into two blocks of four plots and the same effect, ABC, is confounded with the blocks in every replicate. The response is the dry weight of lentil (mg per 10 plants). The author rearranged the measured observations of the original RCBD to show several block schemes; this is the complete-confounding layout (Appendix 4). Analyse with the 14 within-replicate blocks as blocks. Test at the 5 % level.",
  list(response = "Dry weight (mg per 10 plants)", treatment = "A", factorB = "B", factorC = "C", block = "Block", levels = list(treatment = LV, factorB = LV, factorC = LV)),
  list(response = "dry weight", unit = "mg per 10 plants", treatment = "A", factorB = "B", factorC = "C", block = "block"), "anova",
  "ABC is confounded with the blocks in all seven replicates, so it cannot be estimated: 6 of the 7 factorial contrasts are estimable. With 14 block intercepts the error has 36 df. B (F = 6330.8), C, A, AB and BC are significant; AC is not (p = 0.192).", d16c),
 p = sdsa(file.path(D("p16"), "analysis", "Dabdoub2011_lentil_partial_confounding.sdsa"), "confounded", "Dabdoub2011_lentil_partial_confounding",
  "Dabdoub (2011) – lentil dry weight, 2^3 in 14 blocks of four, ABC confounded in replicates 1 to 4 and AC in 5 to 7 (partial confounding)",
  "The same 2^3 factorial with seven replicates, each split into two blocks of four plots, but now ABC is confounded with the blocks in replicates 1 to 4 and AC in replicates 5 to 7 (partial confounding, Appendix 6). Every effect is then estimated from the replicates in which it is not confounded. The response is the dry weight of lentil (mg per 10 plants). Analyse with the 14 within-replicate blocks as blocks. Test at the 5 % level.",
  list(response = "Dry weight (mg per 10 plants)", treatment = "A", factorB = "B", factorC = "C", block = "Block", levels = list(treatment = LV, factorB = LV, factorC = LV)),
  list(response = "dry weight", unit = "mg per 10 plants", treatment = "A", factorB = "B", factorC = "C", block = "block"), "anova",
  "Partial confounding: ABC is estimated from replicates 5 to 7 and AC from replicates 1 to 4, so all 7 contrasts are estimable and the error has 35 df. AC (p = 0.195) and ABC (p = 0.171) are not significant; B, C, A, AB and BC are.", d16p))
save_out(r16$c, file.path(D("p16"), "analysis", "StatDesign_app_output_complete_confounding.txt")); save_out(r16$p, file.path(D("p16"), "analysis", "StatDesign_app_output_partial_confounding.txt")); R$p16 <- r16

# ============ 17 Rios: a blocked 2^(6-2) and its augmentation ============
x <- rd("17_blocked_fraction_augmentation.csv")
d17 <- data.frame(Run = x$run, Stage = x$stage, Block = x$block, A = x$A, B = x$B, C = x$C, D = x$D, E = x$E, F = x$F, `A×B (AB)` = x$AB, `A×C (AC)` = x$AC, `A×D (AD)` = x$AD,
                  `Noise 1 (Z1)` = x$Z1, `Noise 2 (Z2)` = x$Z2, `Noise 3 (Z3)` = x$Z3, `Response (simulated)` = x$response_simulated, check.names = FALSE)
wcsv(d17, file.path(D("p17"), "data", "Rios2021_blocked_fraction_26_runs_Table4.csv")); cp_src("17_blocked_fraction_augmentation.csv", D("p17"))
d17i <- d17[d17$Stage == "initial", c("A", "B", "C", "D", "E", "F", "Response (simulated)")]
r17 <- sdsa(file.path(D("p17"), "analysis", "Rios2021_initial_16_run_fraction.sdsa"), "frac", "Rios2021_initial_16_run_fraction",
  "Rios et al. (2021) – the initial 16-run 2^(6-2) fraction of Table 4, main effects and aliased interactions (blocks not modelled)",
  "Table 4 gives a 16-run resolution IV fraction of six two-level factors (A to F), run in eight blocks of two, and then 10 added runs; the response is a published simulation. This analysis uses the first 16 runs as a 2^(6-2) fraction with defining relation I = ABCE = ABDF = CDEF. The two-factor interactions are aliased with each other and are the effects the blocks are confounded with, so the block-to-block variation cannot be separated from them here; the block structure and the effect of the added runs are examined in the independent check (rank of the model matrix). Test at the 5 % level.",
  list(response = "Response (simulated)", treatment = "A", factorB = "B", factorC = "C", factorD = "D", factorE = "E", extra = "F", levels = list(treatment = LV, factorB = LV, factorC = LV, factorD = LV, factorE = LV, F = LV)),
  list(response = "response", unit = "", treatment = "A", factorB = "B", factorC = "C", factorD = "D", factorE = "E"), "anova",
  "The 16 initial runs form a 2^(6-2) fraction (I = ABCE = ABDF = CDEF, resolution IV): every main effect is aliased with three-factor interactions only. The main effects A to D and the sets AB, AC and AD are significant against the error pooled from the small effects (E and F, aliased with three-factor interactions, are among them). The two-factor interactions are confounded with the blocks of the original experiment, which the page cannot model.", d17i)
save_out(r17, file.path(D("p17"), "analysis", "StatDesign_app_output_initial_fraction.txt")); R$p17 <- r17

# ============ 18 Meylan: torque on textured cast iron, 2^(4-1) ============
x <- rd("18_cast_iron_torque.csv")
d18 <- data.frame(Texture = x$texture, `Run order` = x$run_order, `Feature depth (µm)` = x$depth_um, `Feature diameter (µm)` = x$diameter_um, `Area fraction (%)` = x$area_fraction_pct,
                  `Sliding direction (°)` = x$direction_deg, `Average maximum torque (N·m)` = x$average_max_torque_nm, check.names = FALSE)
wcsv(d18, file.path(D("p18"), "data", "Meylan2018_textured_cast_iron_torque_8_runs_Table2.csv")); cp_src("18_cast_iron_torque.csv", D("p18"))
r18 <- sdsa(file.path(D("p18"), "analysis", "Meylan2018_torque_fraction.sdsa"), "frac", "Meylan2018_torque_fraction",
  "Meylan, Saeidi & Wasmer (2018) – average maximum torque on textured cast iron, a 2^(4-1) fraction with I = ABCD",
  "Eight texture runs (Table 2) form a half fraction of a 2^4 design: feature depth (A, 10 or 50 µm), feature diameter (B, 100 or 300 µm), area fraction (C, 5 or 10 %) and sliding direction (D, 15° or 90°). The response is the run-level average maximum torque (N·m). The defining relation is I = ABCD (resolution IV), so each two-factor interaction is aliased with another (AB = CD, AC = BD, AD = BC). The paper's reduced model has A, B, C and AB; the three remaining contrasts (D, AC, AD) are pooled into the error (3 df). Test at the 5 % level.",
  list(response = "Average maximum torque (N·m)", treatment = "Feature depth (µm)", factorB = "Feature diameter (µm)", factorC = "Area fraction (%)", factorD = "Sliding direction (°)", levels = list(treatment = c("10", "50"), factorB = c("100", "300"), factorC = c("5", "10"), factorD = c("15", "90"))),
  list(response = "average maximum torque", unit = "N·m", treatment = "feature depth", factorB = "feature diameter", factorC = "area fraction", factorD = "sliding direction"), "anova",
  "I = ABCD is verified (resolution IV) and AB = CD. With D, AC and AD pooled into the error (3 df), the AB (= CD) alias set gives F(1, 3) = 16.96, p = 0.0259, the value in the practice catalog; A, B and C are not significant (p = 0.16, 0.14, 0.14).", d18, settings = list(pool_sel = c("D", "AC", "AD")))
save_out(r18, file.path(D("p18"), "analysis", "StatDesign_app_output_torque.txt")); R$p18 <- r18

# ============ 19 Abd-Alrazzaq: CNC spinning, 2^(6-2) observed twice ============
x <- rd("19_cnc_spinning_screening.csv")
d19 <- data.frame(Run = x$run, `Feed (mm/rev)` = x$feed_mm_per_rev, `Mandrel speed (rpm)` = x$mandrel_rpm, `Sheet thickness (mm)` = x$sheet_thickness_mm, `Passes` = x$passes,
                  `Spinning ratio` = x$spinning_ratio, Lubrication = x$lubrication, `Maximum thinning (%)` = x$maximum_thinning_pct, `Springback (mm)` = x$springback_mm,
                  `Surface roughness (µm)` = x$surface_roughness_um, `Out-of-roundness (µm)` = x$out_of_roundness_um, check.names = FALSE)
wcsv(d19, file.path(D("p19"), "data", "AbdAlrazzaq2018_CNC_spinning_32_runs_TableA1.csv")); cp_src("19_cnc_spinning_screening.csv", D("p19"))
r19 <- sdsa(file.path(D("p19"), "analysis", "AbdAlrazzaq2018_max_thinning_fraction.sdsa"), "frac", "AbdAlrazzaq2018_max_thinning_fraction",
  "Abd-Alrazzaq, Ahmed & Younes (2018) – maximum thinning (%) of aluminum cups, a 2^(6-2) fraction run twice (32 runs)",
  "Six factors were screened in a resolution IV quarter fraction with 16 distinct settings, each observed twice (32 runs, Appendix A, Table A1): feed (A), mandrel speed (B), sheet thickness (C), number of passes (D), spinning ratio (E) and lubrication (F, without or with). The response is the maximum thinning of the cup wall (%). The repeats give a pure error with 16 df. Test at the 5 % level.",
  list(response = "Maximum thinning (%)", treatment = "Feed (mm/rev)", factorB = "Mandrel speed (rpm)", factorC = "Sheet thickness (mm)", factorD = "Passes", factorE = "Spinning ratio", extra = "Lubrication",
       levels = list(treatment = c("0.2", "1"), factorB = c("191", "790"), factorC = c("2", "3"), factorD = c("10", "20"), factorE = c("1.26", "1.7"), Lubrication = c("without", "with"))),
  list(response = "maximum thinning", unit = "%", treatment = "feed", factorB = "mandrel speed", factorC = "sheet thickness", factorD = "number of passes", factorE = "spinning ratio"), "anova",
  "The pure-error sum of squares of the 16 repeated settings is 109.02395 on 16 df, the value in the practice catalog. Feed (F = 558.7), the E set (F = 374), sheet thickness (F = 70.5) and most of the aliased interaction sets are significant; lubrication (p = 0.72), BD + CF (p = 0.17) and the two four-factor sets (p = 0.25, 0.41) are not. The generators ADEF and BCDF come out +1 with the stated coding (the catalog says −1); see the README.", d19)
save_out(r19, file.path(D("p19"), "analysis", "StatDesign_app_output_max_thinning.txt")); R$p19 <- r19

# ============ 20 Chinloy: 3^(5-1) fraction of sugar-cane manuring ============
x <- rd("chinloy.fractionalfactorial.csv")
d20 <- data.frame(Block = x$block, Row = x$row, Column = x$col, Treatment = x$trt, `Nitrogen (N)` = x$n, `Phosphate (P)` = x$p, `Potash (K)` = x$k, `Factor B` = x$b, `Factor M` = x$m, Yield = x$yield, check.names = FALSE)
wcsv(d20, file.path(D("p20"), "data", "Chinloy1953_sugar_cane_81_plots_one_third_fraction.csv")); cp_src("chinloy.fractionalfactorial.csv", D("p20"))
r20 <- sdsa(file.path(D("p20"), "analysis", "Chinloy1953_sugar_cane_N_P_K_factorial.sdsa"), "fact", "Chinloy1953_sugar_cane_N_P_K_factorial",
  "Chinloy, Innes & Finney (1953) – sugar-cane yield of the 81 plots of the one-third fraction, nitrogen × phosphate × potash (blocks and the factors B and M not modelled)",
  "A one-third fraction (81 plots in 9 blocks of 9) of a five-factor, three-level manuring experiment: nitrogen (N), phosphate (P), potash (K) and two more factors, B and M, each at levels 0, 1 and 2. The fraction is balanced: every combination of N, P and K occurs exactly three times. This analysis treats the three factors N, P and K as a 3 × 3 × 3 factorial with three replicates per cell (81 plots); the blocks and the factors B and M are not in this model (the page does not fit a fraction of three-level factors or blocks that do not hold every treatment). The paper's own model, with blocks, the five main effects and the four N × other interactions, is fitted in the independent check. Test at the 5 % level.",
  list(response = "Yield", treatment = "Nitrogen (N)", factorB = "Phosphate (P)", factorC = "Potash (K)", levels = list(treatment = c("0", "1", "2"), factorB = c("0", "1", "2"), factorC = c("0", "1", "2"))),
  list(response = "yield", unit = "", treatment = "nitrogen", factorB = "phosphate", factorC = "potash"), "anova",
  "A simplification: N, P and K as a 3 × 3 × 3 factorial in a CRD, ignoring the blocks, B and M. Phosphate is significant (p = 0.003) and nitrogen almost (p = 0.097); the block, B and M effects (all significant in the paper's model) fall into the error here. See the README: this is not the paper's Table 6 model.", d20)
save_out(r20, file.path(D("p20"), "analysis", "StatDesign_app_output_sugar_cane_NPK.txt")); R$p20 <- r20

# ============ 21 Shuyi: optical loss, Graeco-Latin 4 x 4 ============
x <- rd("21_optical_film_loss.csv")
d21 <- data.frame(`Table row` = x$table_row, `Run order` = x$run_order, Argon = x$argon_level, Oxygen = x$oxygen_level, Power = x$power_level, Temperature = x$temperature_level, `Optical loss (dB/cm)` = x$loss_db_per_cm, check.names = FALSE)
wcsv(d21, file.path(D("p21"), "data", "Shuyi2002_optical_loss_16_runs_Table2.csv")); cp_src("21_optical_film_loss.csv", D("p21"))
r21 <- sdsa(file.path(D("p21"), "analysis", "Shuyi2002_optical_loss_graeco_latin.sdsa"), "glsd", "Shuyi2002_optical_loss_graeco_latin",
  "Shuyi et al. (2002) – optical loss of aluminum oxide films, an L16 array read as a 4 × 4 Graeco-Latin square",
  "Sixteen aluminum oxide films were made at four levels (L1 to L4) of four factors: argon flow, oxygen flow, sputtering power and substrate temperature (Table 2), and the optical loss (dB/cm) was measured. The 16 runs form an orthogonal array in which every pair of factors has all 16 ordered level pairs once, so they are analysed as a Graeco-Latin square: argon in the rows, oxygen in the columns, power as the Latin treatment and temperature as the Greek treatment. The levels are the printed design matrix (one row's printed physical settings look inconsistent with its code). Test at the 5 % level.",
  list(response = "Optical loss (dB/cm)", treatment = "Power", greek = "Temperature", row = "Argon", column = "Oxygen"),
  list(response = "optical loss", unit = "dB/cm", treatment = "power", greek = "temperature", row = "argon flow", column = "oxygen flow"), "anova",
  "No effect is significant: argon p = 0.651, oxygen p = 0.903, power p = 0.286, temperature p = 0.280, with 3 residual df, as in the paper's decisions. The total sum of squares recomputed from the printed responses is 20.3346; Table 3 of the paper prints 68.666.", d21)
save_out(r21, file.path(D("p21"), "analysis", "StatDesign_app_output_optical_loss.txt")); R$p21 <- r21

# ============ 22 Huang: cordierite ceramics, Graeco-Latin 4 x 4 (two responses) ============
x <- rd("22_cordierite_ceramics.csv")
d22 <- data.frame(Run = x$run, `Sintering temperature (°C)` = x$sintering_temp_c, `Holding time (h)` = x$holding_time_h, `Pore former (%)` = x$pore_former_pct, `Sintering aid (%)` = x$sintering_aid_pct,
                  `Porosity (%)` = x$porosity_pct, `Compressive strength (MPa)` = x$compressive_strength_mpa, `Thermal shock cycles` = x$thermal_shock_cycles, check.names = FALSE)
wcsv(d22, file.path(D("p22"), "data", "Huang2025_cordierite_16_runs_Table2.csv")); cp_src("22_cordierite_ceramics.csv", D("p22"))
rl22 <- list(treatment = "pore former", greek = "sintering aid", row = "sintering temperature", column = "holding time")
ro22 <- function(resp) list(response = resp, treatment = "Pore former (%)", greek = "Sintering aid (%)", row = "Sintering temperature (°C)", column = "Holding time (h)")
st22 <- "Honeycomb cordierite ceramics were made in 16 runs of an L16 orthogonal array (Table 2): sintering temperature (800, 900, 1000, 1150 °C), holding time (1 to 4 h), pore former (0, 5, 10, 15 %) and sintering aid (6, 9, 12, 15 %). The four columns have all 16 ordered level pairs for each pair of factors, so the table is read as a 4 × 4 Graeco-Latin square: temperature in the rows, holding time in the columns, pore former as the Latin treatment and sintering aid as the Greek treatment. The paper itself uses range analysis; the ANOVA is calculated from Table 2. Test at the 5 % level."
r22 <- list(
 p = sdsa(file.path(D("p22"), "analysis", "Huang2025_porosity_graeco_latin.sdsa"), "glsd", "Huang2025_porosity_graeco_latin", "Huang et al. (2025) – porosity (%) of cordierite ceramics, 4 × 4 Graeco-Latin square", paste(st22, "The response is the porosity (%)."),
          ro22("Porosity (%)"), c(list(response = "porosity", unit = "%"), rl22), "anova",
          "Holding time is the only significant factor (F = 9.963, p = 0.0455) with 3 residual df, as in the practice catalog; temperature p = 0.153, pore former p = 0.221, sintering aid p = 0.168.", d22[c("Sintering temperature (°C)", "Holding time (h)", "Pore former (%)", "Sintering aid (%)", "Porosity (%)")]),
 s = sdsa(file.path(D("p22"), "analysis", "Huang2025_strength_graeco_latin.sdsa"), "glsd", "Huang2025_strength_graeco_latin", "Huang et al. (2025) – compressive strength (MPa) of cordierite ceramics, 4 × 4 Graeco-Latin square", paste(st22, "The response is the compressive strength (MPa)."),
          ro22("Compressive strength (MPa)"), c(list(response = "compressive strength", unit = "MPa"), rl22), "anova",
          "For the strength the ranking changes: sintering temperature is by far the most important (F = 368, p = 0.0002), then holding time (p = 0.025) and pore former (p = 0.042); the sintering aid is not significant (p = 0.575).", d22[c("Sintering temperature (°C)", "Holding time (h)", "Pore former (%)", "Sintering aid (%)", "Compressive strength (MPa)")]))
save_out(r22$p, file.path(D("p22"), "analysis", "StatDesign_app_output_porosity.txt")); save_out(r22$s, file.path(D("p22"), "analysis", "StatDesign_app_output_strength.txt")); R$p22 <- r22

# ============ 23 Eden & Fisher: potash, two 4 x 4 Latin squares ============
e <- rd("eden.potato.csv"); sq <- function(y) { s <- e[e$year == y, ]; data.frame(Row = s$row, Column = s$col, `Potash treatment` = s$trt, `Yield` = s$yield, check.names = FALSE) }
d23a <- sq("1925a"); d23b <- sq("1926a")
wcsv(d23a, file.path(D("p23"), "data", "EdenFisher1929_potato_1925a_4x4_latin_square.csv")); wcsv(d23b, file.path(D("p23"), "data", "EdenFisher1929_potato_1926a_4x4_latin_square.csv")); cp_src("eden.potato.csv", D("p23"))
st23 <- function(y, tab) sprintf("The trial of %s on the response of the potato to potash was laid out as a 4 × 4 Latin square: the four potash treatments (M, O, P, S) each appear once in every row and every column. The response is the plot yield. Test at the 5 %% level and compare with Table %s of the paper (not in the pack).", y, tab)
rl23 <- list(treatment = "potash treatment", row = "row", column = "column")
r23 <- list(
 a = sdsa(file.path(D("p23"), "analysis", "EdenFisher1929_potash_1925a_latin_square.sdsa"), "lsd", "EdenFisher1929_potash_1925a_latin_square", "Eden & Fisher (1929) – potato yield and potash treatment, 1925a 4 × 4 Latin square", st23("1925a", "2"),
          list(response = "Yield", treatment = "Potash treatment", row = "Row", column = "Column"), c(list(response = "yield", unit = ""), rl23), "anova",
          "Potash treatment is highly significant (F = 120.5, p < 0.0001); columns are significant (p = 0.033), rows are not (p = 0.257). The residual has 6 df.", d23a),
 b = sdsa(file.path(D("p23"), "analysis", "EdenFisher1929_potash_1926a_latin_square.sdsa"), "lsd", "EdenFisher1929_potash_1926a_latin_square", "Eden & Fisher (1929) – potato yield and potash treatment, 1926a 4 × 4 Latin square", st23("1926a", "4"),
          list(response = "Yield", treatment = "Potash treatment", row = "Row", column = "Column"), c(list(response = "yield", unit = ""), rl23), "anova",
          "Potash treatment is significant (F = 20.86, p = 0.0014) and so are the rows (p = 0.0065); the columns are not (p = 0.075). The residual has 6 df.", d23b))
save_out(r23$a, file.path(D("p23"), "analysis", "StatDesign_app_output_1925a.txt")); save_out(r23$b, file.path(D("p23"), "analysis", "StatDesign_app_output_1926a.txt")); R$p23 <- r23

# ============ 24 Cochran: wireworms, 5 x 5 Latin square, raw and square-root counts ============
w <- rd("cochran.wireworms.csv")
d24 <- data.frame(Row = w$row, Column = w$col, Treatment = w$trt, `Wireworm count` = w$worms, `sqrt(count + 1)` = round(sqrt(w$worms + 1), 6), check.names = FALSE)
wcsv(d24, file.path(D("p24"), "data", "Cochran1940_wireworms_5x5_latin_square.csv")); cp_src("cochran.wireworms.csv", D("p24"))
st24 <- "The number of wireworms in 25 plots was counted in a 5 × 5 Latin square with five fumigant treatments (K, M, N, O, P), each once in every row and column. The residual has 12 df. Test at the 5 % level."
r24 <- list(
 r = sdsa(file.path(D("p24"), "analysis", "Cochran1940_wireworms_raw_counts.sdsa"), "lsd", "Cochran1940_wireworms_raw_counts", "Cochran (1940) – wireworm counts, 5 × 5 Latin square, raw counts", paste(st24, "The response is the raw count."),
          list(response = "Wireworm count", treatment = "Treatment", row = "Row", column = "Column"), list(response = "wireworm count", unit = "", treatment = "fumigant treatment", row = "row", column = "column"), "anova",
          "On the raw counts the treatment effect is not significant (F = 2.90, p = 0.068); rows p = 0.11, columns p = 0.66.", d24[c("Row", "Column", "Treatment", "Wireworm count")]),
 s = sdsa(file.path(D("p24"), "analysis", "Cochran1940_wireworms_sqrt_counts.sdsa"), "lsd", "Cochran1940_wireworms_sqrt_counts", "Cochran (1940) – wireworm counts, 5 × 5 Latin square, square-root transform sqrt(count + 1)", paste(st24, "The response is sqrt(count + 1), the usual transform for counts."),
          list(response = "sqrt(count + 1)", treatment = "Treatment", row = "Row", column = "Column"), list(response = "square root of the count plus one", unit = "", treatment = "fumigant treatment", row = "row", column = "column"), "anova",
          "After the square-root transform the treatment effect is significant (F = 4.41, p = 0.020): the decision changes with the scale. Rows p = 0.19, columns p = 0.67.", d24[c("Row", "Column", "Treatment", "sqrt(count + 1)")]))
save_out(r24$r, file.path(D("p24"), "analysis", "StatDesign_app_output_raw_counts.txt")); save_out(r24$s, file.path(D("p24"), "analysis", "StatDesign_app_output_sqrt_counts.txt")); R$p24 <- r24

# ============ 26 Ryder: groundnut, RCBD, and the suspected label swap ============
g <- rd("ryder.groundnut.csv")
d26 <- data.frame(Block = g$block, Row = g$row, Column = g$col, Variety = g$gen, `Wet yield (kg/plot)` = g$wet, `Dry yield (kg/plot)` = g$dry, check.names = FALSE)
d26s <- d26; i <- which(d26s$Block == "B3" & d26s$Variety == "A"); j <- which(d26s$Block == "B3" & d26s$Variety == "B")
d26s[c(i, j), "Dry yield (kg/plot)"] <- d26[c(j, i), "Dry yield (kg/plot)"]
wcsv(d26, file.path(D("p26"), "data", "Ryder1981_groundnut_24_plots_published.csv")); wcsv(d26s, file.path(D("p26"), "data", "Ryder1981_groundnut_24_plots_block3_A_B_swapped_hypothesis.csv")); cp_src("ryder.groundnut.csv", D("p26"))
st26 <- "Six groundnut varieties (A to F) were grown in four randomized blocks of six plots, and the dry yield (kg/plot) was recorded. The two plots of varieties A and B in block 3 have the two largest residuals of the additive model, and Ryder suspected that their labels were swapped. Analyse the dry yield with the blocks as blocks. Test at the 5 % level."
r26 <- list(
 p = sdsa(file.path(D("p26"), "analysis", "Ryder1981_groundnut_dry_yield_published.sdsa"), "rcbd", "Ryder1981_groundnut_dry_yield_published", "Ryder (1981) – groundnut dry yield, RCBD, the published values", st26,
          list(response = "Dry yield (kg/plot)", treatment = "Variety", block = "Block"), list(response = "dry yield", unit = "kg/plot", treatment = "variety", block = "block"), "anova",
          "As published: F(variety) = 2.74, p = 0.059, not significant; the residuals of variety A and variety B in block 3 are −1.12 and +1.30 kg/plot, far outside the other 22 (|r| < 0.9).", d26[c("Variety", "Block", "Dry yield (kg/plot)")]),
 s = sdsa(file.path(D("p26"), "analysis", "Ryder1981_groundnut_dry_yield_block3_swapped.sdsa"), "rcbd", "Ryder1981_groundnut_dry_yield_block3_swapped", "Ryder (1981) – groundnut dry yield, RCBD, after swapping the dry yields of A and B in block 3 (sensitivity analysis)", paste(st26, "This copy swaps the two dry yields (a hypothesis, not a correction: the published values remain in the source data)."),
          list(response = "Dry yield (kg/plot)", treatment = "Variety", block = "Block"), list(response = "dry yield", unit = "kg/plot", treatment = "variety", block = "block"), "anova",
          "With the two yields swapped the error mean square falls from 0.439 to 0.182 and the variety effect becomes significant (F = 10.83, p = 0.0001): the conclusion depends on whether the plot labels are right.", d26s[c("Variety", "Block", "Dry yield (kg/plot)")]))
save_out(r26$p, file.path(D("p26"), "analysis", "StatDesign_app_output_published.txt")); save_out(r26$s, file.path(D("p26"), "analysis", "StatDesign_app_output_swapped.txt")); R$p26 <- r26

# ============ 27 Gilmour: wheat varieties in three replicates, the complete RCBD part ============
sp <- rd("gilmour.serpentine.csv"); tt <- table(sp$gen, sp$rep); ok <- rownames(tt)[apply(tt == 1, 1, all)]
d27all <- data.frame(Replicate = sp$rep, Variety = sp$gen, Row = sp$row, Column = sp$col, Yield = sp$yield, check.names = FALSE)
d27 <- d27all[d27all$Variety %in% ok, ]; d27 <- d27[order(d27$Variety, d27$Replicate), ]
wcsv(d27all, file.path(D("p27"), "data", "Gilmour1997_serpentine_all_330_plots.csv")); wcsv(d27, file.path(D("p27"), "data", "Gilmour1997_serpentine_RCBD_104_varieties_312_plots.csv")); cp_src("gilmour.serpentine.csv", D("p27"))
r27 <- sdsa(file.path(D("p27"), "analysis", "Gilmour1997_wheat_yield_RCBD.sdsa"), "rcbd", "Gilmour1997_wheat_yield_RCBD",
  "Gilmour, Cullis & Verbyla (1997) – wheat yield of 104 varieties in 3 replicates, additive RCBD",
  "A wheat variety trial was laid out in three replicates of 110 plots in a serpentine field (330 plots, field coordinates row and column). Three check varieties (TINCURRIN, VF655 and WW1477) are sown twice in every replicate; the other 104 varieties appear exactly once in each replicate. For the simple RCBD exercise only these 104 varieties (312 plots) are kept, with the replicate as the block. Test at the 5 % level. The paper applies a fuller spatial analysis.",
  list(response = "Yield", treatment = "Variety", block = "Replicate"), list(response = "yield", unit = "", treatment = "variety", block = "replicate"), "anova",
  "Treated as an RCBD with the three replicates as blocks, the 104 varieties differ (F = 1.38, p = 0.027, 103 and 206 df; the replicates differ strongly, F = 91.7), but the residual checks flag non-constant variance and dependence between neighbouring plots. The spatial layout (rows and columns of the serpentine) is not used by the page: the residuals can be mapped in the independent check.", d27[c("Variety", "Replicate", "Yield")])
save_out(r27, file.path(D("p27"), "analysis", "StatDesign_app_output_wheat_yield.txt")); R$p27 <- r27

# ============ 28 Chadha: printed ABS patches, replicated 2^3 ============
x <- rd("28_printed_abs_patches.csv")
d28 <- data.frame(Setting = x$sample, Specimen = x$replicate, `Print speed (mm/s)` = x$print_speed_mm_per_s, `Raster angle (°)` = x$raster_angle_deg, `Deposition temperature (°C)` = x$deposition_temp_c,
                  `Force at failure (N)` = x$force_at_failure_n, `Maximum displacement (mm)` = x$max_displacement_mm, check.names = FALSE)
wcsv(d28, file.path(D("p28"), "data", "Chadha2022_printed_ABS_patches_16_specimens_Tables2_3.csv")); cp_src("28_printed_abs_patches.csv", D("p28"))
r28 <- sdsa(file.path(D("p28"), "analysis", "Chadha2022_force_at_failure_2cubed.sdsa"), "twok", "Chadha2022_force_at_failure_2cubed",
  "Chadha, James, Jasiuk & Patterson (2022) – force at failure of printed patches on cracked ABS bars, replicated 2^3",
  "Printed patches on cracked ABS bars were made at eight settings of print speed (10 or 50 mm/s), raster angle (0/90° or 45/135°) and deposition temperature (220 or 240 °C), with two specimens at each setting (16 specimens). The response is the force at failure (N); the published control means are outside the factorial. The repeats give 8 df of pure error. Test at the 5 % level. The paper's Table 4 uses a Box-Cox transformation; this analysis is on the raw scale.",
  list(response = "Force at failure (N)", treatment = "Print speed (mm/s)", factorB = "Raster angle (°)", factorC = "Deposition temperature (°C)", levels = list(treatment = c("10", "50"), factorB = c("0/90", "45/135"), factorC = c("220", "240"))),
  list(response = "force at failure", unit = "N", treatment = "print speed", factorB = "raster angle", factorC = "deposition temperature"), "anova",
  "The mean force is 2122.50 N at 10 mm/s and 1843.25 N at 50 mm/s. All seven effects are in the model and the pure-error sum of squares is 21 382 N² on 8 df, as in the catalog. Print speed, deposition temperature and their interaction are significant on the raw scale; the paper's p-values require its Box-Cox transformation, which is not reproduced here.", d28[c("Print speed (mm/s)", "Raster angle (°)", "Deposition temperature (°C)", "Force at failure (N)")])
save_out(r28, file.path(D("p28"), "analysis", "StatDesign_app_output_force_at_failure.txt")); R$p28 <- r28

# ============ 29 Piepho & Edmondson: turnips, 5 x 4 factorial in 3 blocks ============
tu <- rd("mead.turnip.csv")
d29 <- data.frame(Block = tu$block, Density = tu$density, Spacing = tu$spacing, `Log yield` = tu$yield, check.names = FALSE)
wcsv(d29, file.path(D("p29"), "data", "PiephoEdmondson2018_turnip_60_plots_log_yield.csv")); cp_src("mead.turnip.csv", D("p29"))
r29 <- sdsa(file.path(D("p29"), "analysis", "PiephoEdmondson2018_turnip_density_spacing.sdsa"), "fact", "PiephoEdmondson2018_turnip_density_spacing",
  "Piepho & Edmondson (2018) – turnip log yield, 5 seeding densities × 4 row spacings in 3 blocks (Mead 1988, Example 12.3)",
  "Turnips were grown at five seeding densities (0.5, 2, 8, 20 and 32) and four row spacings (4, 8, 16 and 32) in three randomized complete blocks (60 plots). The response is the log of the yield (the column already holds the log yield). Test the density, the spacing and their interaction at the 5 % level.",
  list(response = "Log yield", treatment = "Density", factorB = "Spacing", block = "Block", levels = list(treatment = c("0.5", "2", "8", "20", "32"), factorB = c("4", "8", "16", "32"))),
  list(response = "log yield", unit = "", treatment = "seeding density", factorB = "row spacing", block = "block"), "anova",
  "Degrees of freedom as expected: density 4, spacing 3, density × spacing 12, error 38. All three are significant: density F = 163.7, spacing F = 7.80 (p = 0.0004) and the interaction F = 2.12 (p = 0.039).", d29)
save_out(r29, file.path(D("p29"), "analysis", "StatDesign_app_output_turnip.txt")); R$p29 <- r29

# ============ 30 Yates: oats, split-plot ============
oa <- rd("yates.oats.csv")
d30 <- data.frame(Block = oa$block, Variety = oa$gen, `Nitrogen (cwt/acre)` = oa$nitro, Row = oa$row, Column = oa$col, `Yield (quarter-lb per subplot)` = oa$yield, `Grain (lb per subplot)` = oa$grain, `Straw (lb per subplot)` = oa$straw, check.names = FALSE)
wcsv(d30, file.path(D("p30"), "data", "Yates1935_oats_72_subplots_split_plot.csv")); cp_src("yates.oats.csv", D("p30"))
r30 <- sdsa(file.path(D("p30"), "analysis", "Yates1935_oats_split_plot.sdsa"), "split", "Yates1935_oats_split_plot",
  "Yates (1935) – oat grain yield, split-plot: three varieties (whole plots) × four nitrogen doses (subplots) in six blocks",
  "In the Rothamsted oats experiment (Yates, 1935) six blocks each held three whole plots, one per oat variety (Golden Rain, Marvellous, Victory), and each whole plot was split into four subplots receiving 0, 0.2, 0.4 and 0.6 cwt of nitrogen per acre (72 subplots). The response is the yield in quarter-pounds per subplot. The variety is the whole-plot factor and is tested against the block × variety error; nitrogen and the variety × nitrogen interaction are tested against the subplot error. Test at the 5 % level.",
  list(response = "Yield (quarter-lb per subplot)", treatment = "Variety", factorB = "Nitrogen (cwt/acre)", block = "Block", wp = "Variety", levels = list(factorB = c("0", "0.2", "0.4", "0.6"))),
  list(response = "yield", unit = "quarter-lb per subplot", treatment = "variety", factorB = "nitrogen dose", block = "block"), "anova",
  "The error degrees of freedom are 10 (block × variety) and 45 (subplots), as in the catalog. Nitrogen is highly significant (F = 37.7, p < 0.0001); the variety (F = 1.49, p = 0.272) and the variety × nitrogen interaction (F = 0.30, p = 0.932) are not.", d30[c("Variety", "Nitrogen (cwt/acre)", "Block", "Yield (quarter-lb per subplot)")])
save_out(r30, file.path(D("p30"), "analysis", "StatDesign_app_output_oats.txt")); R$p30 <- r30

cat("\n== built the analyses ==\n")
for (n in names(R)) { r <- R[[n]]; rr <- if (!is.null(r$summary)) list(r) else r
  for (k in names(rr)) cat(n, k, ":", rr[[k]]$kind, "| p =", paste(signif(unlist(rr[[k]]$summary$p), 4), collapse = ", "), "\n") }
saveRDS(lapply(R, function(r) if (!is.null(r$summary)) list(summary = r$summary, kind = r$kind) else lapply(r, function(z) list(summary = z$summary, kind = z$kind))), file.path(Sys.getenv("TMPDIR", tempdir()), "papers_16_30_summaries.rds"))

# ---------- independent checks in base R, with their printed output ----------
FIT <- function(f) paste0("fit <- ", f)
checks <- list(
 p16 = c("# Independent check of paper 16 (Dabdoub 2011): which effect is confounded with the blocks in each replicate, and the ANOVA with the 14 blocks. Base R only.",
   "for (f in c('Dabdoub2011_lentil_complete_confounding_7_replicates.csv', 'Dabdoub2011_lentil_partial_confounding_7_replicates.csv')) {",
   "  d <- read.csv(file.path('../data', f), check.names = FALSE); y <- d[['Dry weight (mg per 10 plants)']]; d$Block <- factor(d$Block)",
   "  cat('\\n##', f, '\\n')",
   "  for (r in unique(d$Replicate)) { s <- d[d$Replicate == r, ]; s$Block <- droplevels(s$Block)",
   "    cst <- function(v) all(tapply(v, s$Block, function(z) length(unique(z))) == 1)   # constant inside every block = confounded",
   "    cat(r, ': ABC confounded =', cst(s$A * s$B * s$C), ' AC confounded =', cst(s$A * s$C), '\\n') }",
   "  fit <- lm(y ~ Block + A * B * C, d); print(anova(fit))",
   "  cat('Not estimable (aliased with the blocks):', paste(names(which(is.na(coef(fit)))), collapse = ', '), '\\n') }",
   "d <- read.csv('../data/Dabdoub2011_lentil_complete_confounding_7_replicates.csv', check.names = FALSE)",
   "cat('\\nData correction: replicate 5, block 2 total =', sum(d[d$Block == 'R5 B2', 'Dry weight (mg per 10 plants)']), '(printed block total 24.9; abc = 2.2, not 8.7)\\n')"),
 p17 = c("# Independent check of paper 17 (Rios et al. 2021): the defining relation of the 16 initial runs and the rank of the model matrix before and after the added runs. Base R only.",
   "d <- read.csv('../data/Rios2021_blocked_fraction_26_runs_Table4.csv', check.names = FALSE)",
   "i <- d$Stage == 'initial'; f <- c('A', 'B', 'C', 'D', 'E', 'F'); M <- as.matrix(d[i, f])",
   "for (len in 2:6) for (cb in combn(6, len, simplify = FALSE)) { v <- apply(M[, cb, drop = FALSE], 1, prod); if (length(unique(v)) == 1) cat('defining word', paste(f[cb], collapse = ''), '= +1\\n') }",
   "X <- function(x) cbind(1, x[['A×B (AB)']], x[['A×C (AC)']], x[['A×D (AD)']], x[['Noise 1 (Z1)']], x[['Noise 2 (Z2)']], x[['Noise 3 (Z3)']])",
   "cat('rank of [1, AB, AC, AD, Z1, Z2, Z3]: initial 16 runs =', qr(X(d[i, ]))$rank, '; with the 10 added runs =', qr(X(d))$rank, '(catalog: 4 and 7)\\n')",
   "B <- model.matrix(~ factor(Block), d[i, ]); cat('block df in the initial design =', qr(B)$rank - 1, '\\n')",
   "cat('2FI columns confounded with the 8 initial blocks:', sum(sapply(combn(6, 2, simplify = FALSE), function(cb) { v <- M[, cb[1]] * M[, cb[2]]; r <- v - B %*% solve(crossprod(B), crossprod(B, v)); sum(r^2) < 1e-9 })), 'of 15\\n')",
   "y <- d[i, 'Response (simulated)']; print(anova(lm(y ~ A + B + C + D + E + F, data = as.data.frame(M))))"),
 p18 = c("# Independent check of paper 18 (Meylan, Saeidi & Wasmer 2018): I = ABCD, the alias AB = CD and the reduced model A + B + C + AB. Base R only.",
   "d <- read.csv('../data/Meylan2018_textured_cast_iron_torque_8_runs_Table2.csv', check.names = FALSE)",
   "hi <- function(v) ifelse(v == max(v), 1, -1)",
   "A <- hi(d[[3]]); B <- hi(d[[4]]); C <- hi(d[[5]]); D <- hi(d[[6]]); y <- d[[7]]",
   "cat('ABCD =', unique(A * B * C * D), ' (I = +ABCD, resolution IV);  AB identical to CD:', all(A * B == C * D), '\\n')",
   "fit <- lm(y ~ A + B + C + A:B); print(anova(fit))",
   "cat(sprintf('AB (= CD): F(1, 3) = %.2f, p = %.4f (catalog: 16.96 and 0.0259)\\n', anova(fit)['A:B', 'F value'], anova(fit)['A:B', 'Pr(>F)']))"),
 p19 = c("# Independent check of paper 19 (Abd-Alrazzaq, Ahmed & Younes 2018): the generators of the 2^(6-2) fraction and the pure error of the 16 repeated settings. Base R only.",
   "d <- read.csv('../data/AbdAlrazzaq2018_CNC_spinning_32_runs_TableA1.csv', check.names = FALSE)",
   "hi <- function(v) ifelse(v == max(v), 1, -1)",
   "M <- cbind(A = hi(d[[2]]), B = hi(d[[3]]), C = hi(d[[4]]), D = hi(d[[5]]), E = hi(d[[6]]), F = ifelse(d$Lubrication == 'with', 1, -1))   # without = -1, with = +1",
   "w <- function(s, M) apply(M[, strsplit(s, '')[[1]], drop = FALSE], 1, prod)",
   "for (s in c('ABCE', 'ADEF', 'BCDF')) cat(s, '=', unique(w(s, M)), '(catalog: ABCE = +1, ADEF = -1, BCDF = -1)\\n')",
   "M2 <- M; M2[, 'F'] <- -M2[, 'F']; cat('with the lubrication coding reversed (without = +1):', paste(c('ABCE', 'ADEF', 'BCDF'), sapply(c('ABCE', 'ADEF', 'BCDF'), function(s) unique(w(s, M2))), sep = ' = '), '\\n')",
   "cat('distinct settings:', nrow(unique(M)), ' runs:', nrow(M), '\\n')",
   "y <- d[['Maximum thinning (%)']]; g <- apply(M, 1, paste, collapse = ','); pe <- sum(tapply(y, g, function(v) sum((v - mean(v))^2)))",
   "cat(sprintf('pure error SS = %.5f on %d df (catalog: 109.02395 on 16)\\n', pe, length(y) - length(unique(g))))",
   "print(anova(lm(y ~ (A + B + C + D + E + F)^2, data = as.data.frame(M))))"),
 p20 = c("# Independent check of paper 20 (Chinloy, Innes & Finney 1953): the one-third fraction and the model of Table 6. Base R only.",
   "d <- read.csv('../data/Chinloy1953_sugar_cane_81_plots_one_third_fraction.csv', check.names = FALSE)",
   "names(d) <- c('block', 'row', 'col', 'trt', 'n', 'p', 'k', 'b', 'm', 'yield'); for (v in c('block', 'n', 'p', 'k', 'b', 'm')) d[[v]] <- factor(d[[v]])",
   "cat('plots:', nrow(d), ' blocks:', nlevels(d$block), ' plots per N x P x K combination:', unique(as.vector(table(d$n, d$p, d$k))), '\\n')",
   "cat('distinct treatments:', nrow(unique(d[c('n', 'p', 'k', 'b', 'm')])), ' (a one-third fraction of 3^5 = 243)\\n')",
   "fit <- lm(yield ~ block + n + p + k + b + m + n:p + n:k + n:b + n:m, d); print(anova(fit)); cat('rank of the Table 6 model =', fit$rank, '\\n')",
   "sat <- lm(yield ~ block + n * p * k * b * m, d); cat('rank of the saturated model =', sat$rank, 'of', nrow(d), 'plots; coefficients not estimable:', sum(is.na(coef(sat))), '\\n')",
   "cat('\\nThe model of the app analysis (N x P x K, no blocks):\\n'); print(anova(lm(yield ~ n * p * k, d)))"),
 p21 = c("# Independent check of paper 21 (Shuyi et al. 2002): the Graeco-Latin structure and the additive model. Base R only.",
   "d <- read.csv('../data/Shuyi2002_optical_loss_16_runs_Table2.csv', check.names = FALSE)",
   "f <- c('Argon', 'Oxygen', 'Power', 'Temperature'); for (v in f) d[[v]] <- factor(d[[v]]); y <- d[['Optical loss (dB/cm)']]",
   "for (cb in combn(f, 2, simplify = FALSE)) cat(cb, ': distinct level pairs =', nrow(unique(d[cb])), ' (16 = every pair once)\\n')",
   "fit <- aov(y ~ Argon + Oxygen + Power + Temperature, d); print(summary(fit)); a <- summary(fit)[[1]]",
   "cat(sprintf('total SS = %.5f (Table 3 prints 68.666); residual df = %d\\n', sum(a[['Sum Sq']]), a['Residuals', 'Df']))"),
 p22 = c("# Independent check of paper 22 (Huang et al. 2025): the Graeco-Latin structure and the ANOVA of porosity and strength. Base R only.",
   "d <- read.csv('../data/Huang2025_cordierite_16_runs_Table2.csv', check.names = FALSE)",
   "f <- c('Sintering temperature (°C)', 'Holding time (h)', 'Pore former (%)', 'Sintering aid (%)'); for (v in f) d[[v]] <- factor(d[[v]])",
   "for (cb in combn(f, 2, simplify = FALSE)) cat(cb, ': distinct level pairs =', nrow(unique(d[cb])), '\\n')",
   "names(d)[match(f, names(d))] <- c('T', 'H', 'P', 'S')",
   "for (r in c('Porosity (%)', 'Compressive strength (MPa)')) { cat('\\n##', r, '\\n'); print(summary(aov(d[[r]] ~ T + H + P + S, d))) }",
   "cat('\\nCatalog: porosity, holding time p = 0.0455 with 3 residual df.\\n')"),
 p23 = c("# Independent check of paper 23 (Eden & Fisher 1929): each 4 x 4 Latin square and its additive ANOVA. Base R only.",
   "for (f in c('EdenFisher1929_potato_1925a_4x4_latin_square.csv', 'EdenFisher1929_potato_1926a_4x4_latin_square.csv')) {",
   "  d <- read.csv(file.path('../data', f), check.names = FALSE); cat('\\n##', f, '\\n')",
   "  names(d) <- c('Row', 'Column', 'Trt', 'Yield'); for (v in c('Row', 'Column', 'Trt')) d[[v]] <- factor(d[[v]])",
   "  cat('every treatment once in every row and column:', all(table(d$Trt, d$Row) == 1) && all(table(d$Trt, d$Column) == 1), '\\n')",
   "  print(summary(aov(Yield ~ Row + Column + Trt, d))); print(tapply(d$Yield, d$Trt, mean)) }"),
 p24 = c("# Independent check of paper 24 (Cochran 1940): the 5 x 5 Latin square on the raw counts and on sqrt(count + 1). Base R only.",
   "d <- read.csv('../data/Cochran1940_wireworms_5x5_latin_square.csv', check.names = FALSE)",
   "names(d) <- c('Row', 'Column', 'Trt', 'Count', 'Root'); for (v in c('Row', 'Column', 'Trt')) d[[v]] <- factor(d[[v]])",
   "cat('Latin square:', all(table(d$Trt, d$Row) == 1) && all(table(d$Trt, d$Column) == 1), '\\n')",
   "cat('\\nraw counts\\n'); print(summary(aov(Count ~ Row + Column + Trt, d)))",
   "cat('\\nsqrt(count + 1)\\n'); print(summary(aov(sqrt(Count + 1) ~ Row + Column + Trt, d)))",
   "cat('\\nPoisson model with row and column effects (the extension in the catalog)\\n'); g <- glm(Count ~ Row + Column + Trt, family = poisson, data = d); print(anova(g, test = 'Chisq'))"),
 p26 = c("# Independent check of paper 26 (Ryder 1981): the additive RCBD, the residuals in block 3 and the swap sensitivity analysis. Base R only.",
   "pub <- read.csv('../data/Ryder1981_groundnut_24_plots_published.csv', check.names = FALSE); sw <- read.csv('../data/Ryder1981_groundnut_24_plots_block3_A_B_swapped_hypothesis.csv', check.names = FALSE)",
   "for (nm in c('pub', 'sw')) { d <- get(nm); d$Block <- factor(d$Block); d$Variety <- factor(d$Variety); fit <- lm(`Dry yield (kg/plot)` ~ Block + Variety, d)",
   "  cat('\\n##', if (nm == 'pub') 'published values' else 'A and B swapped in block 3', '\\n'); print(anova(fit))",
   "  r <- setNames(round(resid(fit), 3), paste(d$Block, d$Variety)); cat('largest |residuals|:\\n'); print(head(sort(abs(r), decreasing = TRUE), 4)) }",
   "d <- pub; d$Block <- factor(d$Block); d$Variety <- factor(d$Variety); r <- resid(lm(`Dry yield (kg/plot)` ~ Block + Variety, d))",
   "cat('\\nblock 3, variety A residual:', round(r[d$Block == 'B3' & d$Variety == 'A'], 3), '; variety B residual:', round(r[d$Block == 'B3' & d$Variety == 'B'], 3), '\\n')"),
 p27 = c("# Independent check of paper 27 (Gilmour, Cullis & Verbyla 1997): the replicate structure, the RCBD and a look at the field pattern. Base R only.",
   "a <- read.csv('../data/Gilmour1997_serpentine_all_330_plots.csv', check.names = FALSE)",
   "t <- table(a$Variety, a$Replicate); cat('plots:', nrow(a), ' distinct varieties:', nrow(t), '(the catalog says 108)\\n'); print(table(t))",
   "cat('varieties with more than one plot in a replicate:', paste(rownames(t)[rowSums(t > 1) > 0], collapse = ', '), '\\n')",
   "d <- read.csv('../data/Gilmour1997_serpentine_RCBD_104_varieties_312_plots.csv', check.names = FALSE); cat('\\nRCBD part:', nrow(d), 'plots,', length(unique(d$Variety)), 'varieties, one plot per variety in each replicate:', all(table(d$Variety, d$Replicate) == 1), '\\n')",
   "d$Variety <- factor(d$Variety); d$Replicate <- factor(d$Replicate); fit <- lm(Yield ~ Replicate + Variety, d); print(anova(fit))",
   "d$res <- resid(fit); cat('\\nMean residual by replicate and field column (a pattern here is what the spatial analysis models):\\n'); print(round(tapply(d$res, d$Column, mean), 1))",
   "cat('correlation of the residual with the field column:', round(cor(d$res, d$Column), 3), ' with the row:', round(cor(d$res, d$Row), 3), '\\n')"),
 p28 = c("# Independent check of paper 28 (Chadha et al. 2022): the full 2^3 analysis of the force at failure, raw scale. Base R only.",
   "d <- read.csv('../data/Chadha2022_printed_ABS_patches_16_specimens_Tables2_3.csv', check.names = FALSE)",
   "names(d)[3:6] <- c('S', 'R', 'T', 'Force'); for (v in c('S', 'R', 'T')) d[[v]] <- factor(d[[v]], levels = sort(unique(d[[v]])))",
   "print(tapply(d$Force, d$S, mean))   # catalog: 2122.50 at 10 mm/s and 1843.25 at 50 mm/s",
   "fit <- aov(Force ~ S * R * T, d); print(summary(fit)); cat('pure error SS =', sum(resid(fit)^2), 'on', df.residual(fit), 'df (catalog: 21,382 on 8)\\n')",
   "cat('\\nThe paper reports a Box-Cox transformation for its Table 4 p-values; it is not reproduced here.\\n')"),
 p29 = c("# Independent check of paper 29 (Piepho & Edmondson 2018): the density x spacing factorial in three blocks. Base R only.",
   "d <- read.csv('../data/PiephoEdmondson2018_turnip_60_plots_log_yield.csv', check.names = FALSE)",
   "for (v in c('Block', 'Density', 'Spacing')) d[[v]] <- factor(d[[v]]); print(table(d$Density, d$Spacing))",
   "a <- anova(lm(`Log yield` ~ Block + Density * Spacing, d)); print(a)",
   "cat('expected df: density 4, spacing 3, interaction 12, error 38; found (block first):', paste(a[['Df']], collapse = ', '), '\\n')",
   "print(round(tapply(d[['Log yield']], list(d$Density, d$Spacing), mean), 2))   # the response across spacing at each density"),
 p30 = c("# Independent check of paper 30 (Yates 1935): the split-plot ANOVA with its two error terms. Base R only.",
   "d <- read.csv('../data/Yates1935_oats_72_subplots_split_plot.csv', check.names = FALSE)",
   "d$Block <- factor(d$Block); d$Variety <- factor(d$Variety); d$N <- factor(d[['Nitrogen (cwt/acre)']]); d$y <- d[['Yield (quarter-lb per subplot)']]",
   "fit <- aov(y ~ Variety * N + Error(Block/Variety), d); print(summary(fit))",
   "cat('error df: whole plots 10, subplots 45 (catalog)\\n')",
   "cat('\\nGrain in lb per subplot is the same data divided by 4:', all(abs(d[['Grain (lb per subplot)']] - d$y / 4) < 1e-9), '\\n')"))
vname <- c(p16 = "Dabdoub2011_verify_confounding", p17 = "Rios2021_verify_fraction_rank", p18 = "Meylan2018_verify_fraction", p19 = "AbdAlrazzaq2018_verify_fraction", p20 = "Chinloy1953_verify_fraction",
           p21 = "Shuyi2002_verify_graeco_latin", p22 = "Huang2025_verify_graeco_latin", p23 = "EdenFisher1929_verify_latin_square", p24 = "Cochran1940_verify_latin_square",
           p26 = "Ryder1981_verify_RCBD", p27 = "Gilmour1997_verify_RCBD", p28 = "Chadha2022_verify_2k", p29 = "PiephoEdmondson2018_verify_factorial", p30 = "Yates1935_verify_split_plot")
for (k in names(dirs)) {
  sc <- file.path(P, dirs[[k]], "scripts", paste0(vname[[k]], ".R")); wr(sc, checks[[k]])
  out <- system2("Rscript", c("-e", shQuote(sprintf("setwd('%s'); source('%s', echo = FALSE, print.eval = TRUE)", dirname(sc), basename(sc)))), stdout = TRUE, stderr = TRUE)
  wr(file.path(P, dirs[[k]], "analysis", paste0(vname[[k]], "_output.txt")), out)
}
cat("Wrote the checks.\n")

# ---------- the link files, READMEs and the registry entries ----------
APP <- "https://boxwish.shinyapps.io/statdesign-studio/"
LICENCE <- "Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog."
NOTE_SRC <- "The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog."
papers <- list(
 p16 = list(num = "16", who = "Dabdoub", year = 2011, journal = "Iraqi Journal of Statistical Sciences", design = "confounded", field = "Agriculture", tally = "yes",
  cite = "Dabdoub, M. A. (2011). Iraqi Journal of Statistical Sciences, 11(2), 163–183. https://doi.org/10.33899/iqjoss.2011.027612", url = "https://doi.org/10.33899/iqjoss.2011.027612",
  extra_links = "PDF with appendices: https://stats.uomosul.edu.iq/index.php/stats/article/download/29357/29199/29486",
  title = "Confounding in a lentil 2^3 experiment: complete and partial", design_txt = "2^3 factorial (A, B, C: planting, herbicide and moisture treatments) in 7 replicates of two blocks of four plots (14 blocks, 56 observations); response = dry weight of lentil (mg per 10 plants). Two layouts of the same observations: ABC confounded in every replicate (complete confounding, Appendix 4) and ABC confounded in replicates 1 to 4 and AC in replicates 5 to 7 (partial confounding, Appendix 6).",
  did = "Rearranged the measured observations of an original randomized complete block experiment to demonstrate several block schemes of a 2^3 factorial (complete and partial confounding) and analysed each.",
  how = "Confounded 2^k page. Response = dry weight; Factor A, B, C = the coded factors (-1, +1); Block = the replicate and block together (14 blocks); the Replicate and Treatment-combination columns are not used. One analysis for each layout.",
  tally_note = "Yes: the confounding pattern, 6 of 7 and 7 of 7 estimable contrasts (catalog)", finding = "ABC cannot be estimated in the complete layout; partial confounding recovers it (and AC) from the other replicates.",
  tt = rbind(c("ABC confounded in all 7 replicates (complete layout)", "Yes", "ABC is constant in every block of every replicate (TRUE for R1 to R7)", "Yes"),
                c("Estimable factorial contrasts, complete layout", "6 of 7", "6 (ABC is not estimable); error df = 36", "Yes"),
                c("Partial layout: ABC in R1 to R4, AC in R5 to R7", "Yes", "ABC constant in blocks of R1 to R4; AC constant in blocks of R5 to R7", "Yes"),
                c("Estimable factorial contrasts, partial layout", "7 of 7", "7; error df = 35", "Yes"),
                c("Data correction, Appendix 4, replicate 5 block 2, abc", "Printed 8.7, used 2.2 (block total 24.9)", "Block total = 24.9 with abc = 2.2", "Yes")),
  ins = c("The same observations give different estimable contrasts in the two layouts: with complete confounding the ABC interaction is lost in all seven replicates; with partial confounding it is estimated from replicates 5 to 7 (F = 1.96, p = 0.171) and AC from replicates 1 to 4 (p = 0.195), and the error then has 35 df instead of 36 because ABC is estimated.",
          "Both layouts agree on the substantive result: factor B dominates (F about 6300), then AB, C, BC and A; AC is not significant.",
          "The 14 block intercepts take 13 df, but the block effect itself is not significant (p = 0.51 and 0.57), so the blocking cost little and gained little here.",
          "Data trap: in Appendix 4 the printed abc of replicate 5, block 2 is 8.7; the CSV uses 2.2, which agrees with the matching observation in Appendix 6 and gives the printed block total of 24.9.",
          "The coded factor names A, B and C are kept as in the CSV: the practice catalog does not say which treatment (planting, herbicide, moisture) each letter stands for."),
  analyses = c("Dabdoub2011_lentil_complete_confounding", "Dabdoub2011_lentil_partial_confounding")),
 p17 = list(num = "17", who = "Ríos et al.", year = 2021, journal = "Engineering Reports", design = "frac", field = "Manufacturing & electronics", tally = "yes",
  cite = "Ríos et al. (2021). Engineering Reports. https://doi.org/10.1002/eng2.12289", url = "https://doi.org/10.1002/eng2.12289", extra_links = "Paper and Table 4: https://onlinelibrary.wiley.com/doi/full/10.1002/eng2.12289",
  title = "Separating interactions from blocks by adding runs", design_txt = "A 16-run, six-factor (A to F) resolution IV quarter fraction 2^(6-2) in eight blocks of two runs, followed by 10 added runs (26 runs, Table 4); the response is a published simulation. The CSV also holds three interaction columns (AB, AC, AD) and three noise factors (Z1 to Z3); `Stage` marks the initial or the augmented experiment.",
  did = "Showed, with a simulated example, that in a blocked fraction the block generators are confounded with interactions and that adding a few runs makes those interactions estimable apart from the blocks.",
  how = "Fractional Factorial page, on the 16 initial runs only: Response = the simulated response; Factor A to E = A to E and the sixth factor F as an extra factor. The page has no blocks for fractions, so the block structure and the augmentation are examined in the independent check by the rank of the model matrix, as the catalog asks.",
  tally_note = "Yes: the ranks 4 (initial) and 7 (with the added runs)", finding = "The 16 initial runs are a 2^(6-2) fraction with I = ABCE = ABDF = CDEF; the added runs lift the rank from 4 to 7.",
  tt = rbind(c("Rank of [1, AB, AC, AD, Z1, Z2, Z3], initial 16 runs", "4", "4", "Yes"),
                c("Rank with the 10 added runs", "7", "7", "Yes"),
                c("Resolution IV fraction, 16 distinct settings, 8 blocks of two", "Yes", "I = ABCE = ABDF = CDEF (resolution IV); 8 blocks, 7 block df; all 15 two-factor interaction columns are in the block space", "Yes")),
  ins = c("In the initial design the three interaction columns AB, AC and AD are indistinguishable from block differences (all 15 two-factor interaction columns lie in the span of the block dummies), which is why the rank is only 4; the 10 added runs give seven independent columns.",
          "On the app side the 16 runs give a clean resolution IV analysis of the main effects: A to D are significant, E and F are not; the AB, AC and AD alias sets also appear large, but in the original blocked experiment they are exactly the effects the blocks absorb, so they should not be interpreted without the augmentation.",
          "Data trap: the response is simulated (published as such), and the block labels must not be used as a proxy for the noise effects Z1 to Z3 in the initial design.",
          "The augmentation has unequal block sizes (block 4 gets three added runs, block 3 none), so the augmented experiment is not a standard design; it needs a model-matrix analysis like the one in the script rather than a balanced ANOVA table."),
  analyses = "Rios2021_initial_16_run_fraction"),
 p18 = list(num = "18", who = "Meylan et al.", year = 2018, journal = "Lubricants", design = "frac", field = "Manufacturing & electronics", tally = "yes",
  cite = "Meylan, Saeidi & Wasmer (2018). Lubricants. https://www.mdpi.com/2075-4442/6/1/2", url = "https://www.mdpi.com/2075-4442/6/1/2", extra_links = "",
  title = "Torque on textured cast iron", design_txt = "2^(4-1) half fraction, I = ABCD (resolution IV), 8 texture runs (Table 2): feature depth A (10, 50 µm), feature diameter B (100, 300 µm), area fraction C (5, 10 %), sliding direction D (15°, 90°); response = run-level average maximum torque (N·m). The seven untextured reference samples are outside the fraction.",
  did = "Used a fractional factorial plan of eight textured surfaces to study how texture geometry and sliding direction change the friction torque, and fitted a reduced model.",
  how = "Fractional Factorial page. Response = average maximum torque; Factor A to D = depth, diameter, area fraction, direction. In step 4 the contrasts D, AC and AD are put into the error (3 df), giving the paper's reduced model A, B, C and AB (= CD).",
  tally_note = "Yes: I = ABCD, AB = CD, F(1, 3) = 16.96, p = 0.0259", finding = "Only the AB (= CD) alias set is significant, and its two interpretations cannot be told apart in the fraction.",
  tt = rbind(c("Defining relation", "I = ABCD (resolution IV)", "ABCD = +1 for all 8 runs", "Yes"),
                c("Alias AB = CD", "Yes", "The AB and CD columns are identical", "Yes"),
                c("F for AB (= CD) in the model A + B + C + AB", "F(1, 3) = 16.96", "F(1, 3) = 16.963", "Yes"),
                c("p for AB (= CD)", "0.0259", "0.02594", "Yes")),
  ins = c("The significant effect is AB, but AB is aliased with CD (area fraction × direction): the fraction cannot say which of the two interactions acts, only the physical reasoning can.",
          "The three residual df exist only because the contrasts D, AC and AD are assumed to be noise; with just 8 runs this is an assumption about effect sparsity, not a pure error.",
          "The app's variance check flags non-constant variance for this model (Breusch-Pagan p = 0.019), which is unsurprising with 8 runs and a pooled error."),
  analyses = "Meylan2018_torque_fraction"),
 p19 = list(num = "19", who = "Abd-Alrazzaq et al.", year = 2018, journal = "Journal of Manufacturing and Materials Processing", design = "frac", field = "Manufacturing & electronics", tally = "partly",
  cite = "Abd-Alrazzaq, Ahmed & Younes (2018). Journal of Manufacturing and Materials Processing, 2(3), 59. https://www.mdpi.com/2504-4494/2/3/59", url = "https://www.mdpi.com/2504-4494/2/3/59", extra_links = "",
  title = "Aluminum cup geometry from CNC sheet spinning", design_txt = "2^(6-2) resolution IV fraction, 16 distinct settings observed twice (32 runs, Appendix A, Table A1): feed A, mandrel speed B, sheet thickness C, passes D, spinning ratio E, lubrication F (without, with). Four numeric responses are in the CSV; the analysis here is for the maximum thinning (%).",
  did = "Screened six process factors of CNC sheet spinning with a fractional factorial and measured the thinning, springback, roughness and out-of-roundness of aluminum cups.",
  how = "Fractional Factorial page. Response = maximum thinning (%); Factor A to E = feed, mandrel speed, sheet thickness, passes, spinning ratio; lubrication is the extra factor F. The repeated settings give the pure error (16 df).",
  tally_note = "Pure error SS 109.02395 on 16 df yes; the generator signs ADEF and BCDF come out +1, not −1", finding = "Feed, spinning ratio-type effects and many aliased interactions are significant; lubrication is not.",
  tt = rbind(c("Generator ABCE", "+1", "+1", "Yes"),
                c("Generator ADEF (lubrication without = −1, with = +1)", "−1", "+1 (it is −1 only if lubrication is coded without = +1)", "No (sign)"),
                c("Generator BCDF (same coding)", "−1", "+1 (−1 only with the reversed lubrication coding)", "No (sign)"),
                c("Distinct settings and repeats", "16 settings, each twice", "16 settings, 32 runs", "Yes"),
                c("Pure-error SS, maximum thinning", "109.02395 on 16 df", "109.02395 on 16 df", "Yes")),
  ins = c("Only the sign of two generators differs, and only for the stated coding: with lubrication coded without = +1 the catalog's signs are obtained, so the catalog's coding note is probably the other way round. The sign does not change any F test, only which half of the 2^6 was run.",
          "The repeats give a true pure error (16 df), so the 15 estimable alias sets can all be tested; with an unreplicated fraction the same table would need pooling.",
          "The app's variance checks react to settings whose two repeats are almost identical (a huge Levene F where there is almost no spread inside a setting), so read that flag with care."),
  analyses = "AbdAlrazzaq2018_max_thinning_fraction"),
 p20 = list(num = "20", who = "Chinloy et al.", year = 1953, journal = "The Journal of Agricultural Science", design = "fact", field = "Agriculture", tally = "partly",
  cite = "Chinloy, Innes & Finney (1953). The Journal of Agricultural Science. https://www.cambridge.org/core/journals/journal-of-agricultural-science/article/abs/an-example-of-fractional-replication-in-an-experiment-on-sugar-cane-manuring/8740BA96CAA75DD5965C0609829C2742",
  url = "https://www.cambridge.org/core/journals/journal-of-agricultural-science/article/abs/an-example-of-fractional-replication-in-an-experiment-on-sugar-cane-manuring/8740BA96CAA75DD5965C0609829C2742",
  extra_links = "Plot-level CSV: https://vincentarelbundock.github.io/Rdatasets/csv/agridat/chinloy.fractionalfactorial.csv",
  title = "Sugarcane yield in a blocked three-level fraction", design_txt = "One-third fraction of a 3^5 design (five three-level factors N, P, K, B, M; 81 of the 243 treatments) in 9 blocks of 9 plots; response = plot yield (agridat `chinloy.fractionalfactorial`).",
  did = "Gave an example of fractional replication in a sugar-cane manuring experiment: a one-third fraction of five three-level factors, blocked so that the main effects and the nitrogen interactions could be estimated.",
  how = "Factorial page (CRD), as a simplification: Factor A, B, C = nitrogen, phosphate, potash; the 81 plots hold every N × P × K combination exactly three times, so the 3 × 3 × 3 factorial with 3 replicates is balanced. The blocks and the factors B and M are not in this model, because the pages do not fit a fraction of three-level factors. The paper's Table 6 model (blocks, five main effects and the four N × other interactions) is fitted in the independent check.",
  tally_note = "Design facts yes; the Table 6 model is only in the R check and was not compared with the paper's printed values", finding = "Phosphate dominates; the paper's model also shows block, B and M effects that the N × P × K analysis leaves in the error.",
  tt = rbind(c("Plots, blocks", "81 plots, blocks 9", "81 plots in 9 blocks", "Yes"),
                c("One-third fraction of 3^5", "Yes", "81 distinct treatments out of 243", "Yes"),
                c("Table 6 model terms (blocks, 5 mains, 4 N × interactions)", "Table 6 values not in the pack", "Fitted: rank 35, 46 residual df (script)", "Not compared"),
                c("Saturated model", "Compare the estimable terms", "Rank 81 of 81 plots: nothing left for error", "Done (script)")),
  ins = c("In the N × P × K analysis only phosphate is significant (F = 6.45, p = 0.003); nitrogen is borderline (p = 0.097). In the Table 6 model, which removes the block, B and M variation from the error, nitrogen (p = 0.010), phosphate, B, M and the N × P interaction (p = 0.034) are all significant: the choice of error changes the conclusions.",
          "The fraction is balanced for N × P × K, but with 9 blocks of 9 plots some effects are necessarily confounded with blocks; the app's factorial page cannot handle that, so this paper is an extension of the three-level fractionation rather than a replication.",
          "Treat 0, 1, 2 as categorical levels, as the catalog says; the labelled CSV keeps the five factors in separate columns."),
  analyses = "Chinloy1953_sugar_cane_N_P_K_factorial"),
 p21 = list(num = "21", who = "Shuyi et al.", year = 2002, journal = "IEEE/LEOS Benelux Chapter Symposium", design = "glsd", field = "Manufacturing & electronics", tally = "partly",
  cite = "Shuyi et al. (2002). IEEE/LEOS Benelux Chapter Symposium. https://photonics-benelux.org/wp-content/uploads/pb-files/proceedings/2002/s02p67.pdf#page=3", url = "https://photonics-benelux.org/wp-content/uploads/pb-files/proceedings/2002/s02p67.pdf#page=3", extra_links = "",
  title = "Optical loss of aluminum oxide films", design_txt = "L16 orthogonal array read as a 4 × 4 Graeco-Latin square: argon flow (rows), oxygen flow (columns), sputtering power (Latin letters) and substrate temperature (Greek letters), each at four levels L1 to L4; 16 measured optical losses (dB/cm), Table 2; `Run order` is kept as metadata.",
  did = "Optimised the sputtering conditions of aluminum oxide films for low optical loss with an orthogonal array and analysed the four factors by ANOVA (Tables 2 and 3).",
  how = "Graeco-Latin Square page. Response = optical loss; Row = argon, Column = oxygen, Treatment = power, Greek letter = temperature. The levels are the printed design matrix; one row's printed physical settings look inconsistent with its code and the stated levels.",
  tally_note = "Decisions yes (all p > 0.05); the total SS is 20.33, not the 68.666 printed in Table 3", finding = "No factor is significant; the recomputed total sum of squares differs from the printed one.",
  tt = rbind(c("Every pair of factors has all 16 ordered level pairs once", "Yes", "Yes, for all 6 pairs", "Yes"),
                c("Residual df", "3", "3", "Yes"),
                c("p-values of the four effects", "All above 0.05", "argon 0.651, oxygen 0.903, power 0.286, temperature 0.280", "Yes"),
                c("Total sum of squares", "68.666 (Table 3)", "20.3346 (recomputed from the printed responses)", "No")),
  ins = c("The significance decisions of the paper are reproduced, but the printed total sum of squares (68.666) cannot be obtained from the printed responses (20.3346): either some responses or the table are mistyped, or the table is for another scale. Students can use this to practise checking a published ANOVA table.",
          "With 3 residual df and a Shapiro-Wilk p of 0.017 for the residuals, the app flags non-normality: with 16 runs and 12 df used by the factors, the F tests have little power and should not be over-read.",
          "Power (p = 0.286) and temperature (p = 0.280) carry the largest sums of squares, but nothing is significant at the 5 % level."),
  analyses = "Shuyi2002_optical_loss_graeco_latin"),
 p22 = list(num = "22", who = "Huang et al.", year = 2025, journal = "Materials", design = "glsd", field = "Civil & materials", tally = "yes",
  cite = "Huang, Wei, Wang & Zhang (2025). Materials, 18(24), 5550. https://www.mdpi.com/1996-1944/18/24/5550", url = "https://www.mdpi.com/1996-1944/18/24/5550", extra_links = "",
  title = "Porosity and strength of honeycomb cordierite ceramics", design_txt = "L16 orthogonal array read as a 4 × 4 Graeco-Latin square: sintering temperature (rows, 800, 900, 1000, 1150 °C), holding time (columns, 1 to 4 h), pore former (Latin letters, 0, 5, 10, 15 %) and sintering aid (Greek letters, 6, 9, 12, 15 %); 16 runs (Table 2) with porosity (%), compressive strength (MPa) and thermal shock cycles.",
  did = "Studied how the sintering temperature, holding time, pore former and sintering aid change the porosity and strength of honeycomb cordierite ceramics with an L16 orthogonal array and range analysis.",
  how = "Graeco-Latin Square page, one analysis for the porosity and one for the compressive strength. The ANOVA is calculated from Table 2; the paper itself uses range analysis.",
  tally_note = "Yes: holding time p = 0.0455 for the porosity, 3 residual df (the paper prints no ANOVA)", finding = "The factor ranking changes between the porosity (holding time) and the strength (sintering temperature).",
  tt = rbind(c("Every pair of factors has all 16 ordered level pairs once", "Yes", "Yes, for all 6 pairs", "Yes"),
                c("Porosity: holding time", "p ≈ 0.0455", "F = 9.963, p = 0.0455", "Yes"),
                c("Residual df", "3", "3", "Yes"),
                c("Strength: factor ranking changes", "Yes", "Temperature F = 368 (p = 0.0002), holding time p = 0.025, pore former p = 0.042, aid p = 0.575", "Yes")),
  ins = c("For the porosity only the holding time is significant; for the strength the sintering temperature dominates (F = 368), then holding time and pore former.  Why the ranking changes is an engineering question that the 16 runs cannot answer; they only show that it does.",
          "With 3 residual df every F test is weak, and the strength has a very small error (MS = 0.014), so even small effects reach significance there.",
          "The paper itself uses range analysis, which ranks the factors but gives no p-values: the ANOVA here is an additional reading of Table 2."),
  analyses = c("Huang2025_porosity_graeco_latin", "Huang2025_strength_graeco_latin")),
 p23 = list(num = "23", who = "Eden & Fisher", year = 1929, journal = "The Journal of Agricultural Science", design = "lsd", field = "Agriculture", tally = "partly",
  cite = "Eden & Fisher (1929). The Journal of Agricultural Science. https://www.cambridge.org/core/journals/journal-of-agricultural-science/article/abs/studies-in-crop-variation-vi-experiments-on-the-response-of-the-potato-to-potash-and-nitrogen/3D858B32BEDB50DBE2341A9559C86319",
  url = "https://www.cambridge.org/core/journals/journal-of-agricultural-science/article/abs/studies-in-crop-variation-vi-experiments-on-the-response-of-the-potato-to-potash-and-nitrogen/3D858B32BEDB50DBE2341A9559C86319",
  extra_links = "Plot-level CSV: https://vincentarelbundock.github.io/Rdatasets/csv/agridat/eden.potato.csv",
  title = "Potato yield and potash source", design_txt = "Two 4 × 4 Latin squares of the qualitative potash trial (agridat `eden.potato`, years 1925a and 1926a, 16 plots each): four potash treatments (M, O, P, S) in rows and columns; response = plot yield. The other trials of the file are not used.",
  did = "Studied the response of the potato to potash and nitrogen (Studies in Crop Variation VI); the qualitative potash trial was a Latin square.",
  how = "Latin Square page. Response = yield; Row, Column = the field rows and columns; Treatment = potash treatment. One analysis for each year (1925a, compared with Table 2; 1926a, compared with Table 4).",
  tally_note = "Latin squares and ANOVA fits done; the paper's Tables 2 and 4 are not in the pack, so the values are not compared", finding = "Potash treatment is significant in both squares; the rows matter in 1926a and the columns in 1925a.",
  tt = rbind(c("Each treatment once in every row and column (both squares)", "Yes", "Yes, 1925a and 1926a", "Yes"),
                c("1925a: potash treatment", "Table 2 (not in the pack)", "F = 120.5, p < 0.0001; columns p = 0.033; rows p = 0.257; residual df 6", "Not compared"),
                c("1926a: potash treatment", "Table 4 (not in the pack)", "F = 20.86, p = 0.0014; rows p = 0.0065; columns p = 0.075; residual df 6", "Not compared")),
  ins = c("The treatment effect is strong in both years (F = 120 and 21), so the potash sources differ; what changes between the years is which blocking direction matters (columns in 1925a, rows in 1926a), a reason for using a Latin square instead of a randomized block design.",
          "With only 6 residual df the F tests are sensitive to a single odd plot; look at the plot-level residuals before reading small differences between sources.",
          "The year 1925b and the other subsets of the file (the nitrogen trials) are different designs and are not used here."),
  analyses = c("EdenFisher1929_potash_1925a_latin_square", "EdenFisher1929_potash_1926a_latin_square")),
 p24 = list(num = "24", who = "Cochran", year = 1940, journal = "The Annals of Mathematical Statistics", design = "lsd", field = "Agriculture", tally = "yes",
  cite = "Cochran, W. G. (1940). The Annals of Mathematical Statistics. https://www.jstor.org/stable/2235680 (the same dataset is documented in connection with Cochran 1938 and Snee 1980)", url = "https://www.jstor.org/stable/2235680",
  extra_links = "Plot-level CSV: https://vincentarelbundock.github.io/Rdatasets/csv/agridat/cochran.wireworms.csv; data dictionary: https://search.r-project.org/CRAN/refmans/agridat/html/cochran.wireworms.html",
  title = "Wireworm counts under fumigant treatments", design_txt = "5 × 5 Latin square, 25 plots (agridat `cochran.wireworms`): row and column blocks, five fumigant treatments (K, M, N, O, P); response = wireworm count.",
  did = "Discussed the analysis of counts (variance-stabilising transformations) and the wireworm experiment is the standard example of a Latin square count data set.",
  how = "Latin Square page. Response = the count (and sqrt(count + 1) in the second analysis); Row, Column = the field rows and columns; Treatment = fumigant. The square has 12 residual df.",
  tally_note = "Yes: 12 residual df; the square-root transform changes the decision", finding = "Raw counts: treatment p = 0.068; sqrt(count + 1): p = 0.020.",
  tt = rbind(c("Residual df of the 5 × 5 square", "12", "12", "Yes"),
                c("Raw counts: treatment", "(compare with sqrt)", "F = 2.90, p = 0.068", "Yes"),
                c("sqrt(count + 1): treatment", "(compare with raw)", "F = 4.41, p = 0.020", "Yes")),
  ins = c("The decision at 5 % changes with the scale: not significant on the raw counts (p = 0.068), significant after the square-root transform (p = 0.020). Counts have a variance that grows with the mean, so the transformed scale is the one whose assumptions are closer to being met.",
          "The Poisson model with row and column effects (extension in the catalog) is run in the independent check as an analysis of deviance.",
          "On both Gaussian scales the row and column effects are not significant, but in the Poisson analysis of deviance the rows are (p = 0.0035) as well as the treatments (p < 0.0001): the model matters as much as the scale."),
  analyses = c("Cochran1940_wireworms_raw_counts", "Cochran1940_wireworms_sqrt_counts")),
 p26 = list(num = "26", who = "Ryder", year = 1981, journal = "Experimental Agriculture", design = "rcbd", field = "Agriculture", tally = "yes",
  cite = "Ryder, K. (1981). Experimental Agriculture. https://doi.org/10.1017/S0014479700011601", url = "https://doi.org/10.1017/S0014479700011601",
  extra_links = "Plot-level CSV: https://vincentarelbundock.github.io/Rdatasets/csv/agridat/ryder.groundnut.csv; data dictionary and sensitivity analysis: https://search.r-project.org/CRAN/refmans/agridat/html/ryder.groundnut.html",
  title = "Groundnut yields and a suspected plot-label swap", design_txt = "Randomized complete block design, 6 varieties (A to F) in 4 blocks, 24 plots (agridat `ryder.groundnut`); primary response = dry yield (kg/plot); the wet yield and the row/column coordinates are kept in the CSV.",
  did = "Analysed a groundnut variety trial in which the dry yields of two plots in block 3 look interchanged.",
  how = "RCBD page. Response = dry yield; Treatment = variety; Block = block. Two analyses: the published values, and a copy in which the dry yields of varieties A and B in block 3 are swapped (the swap is a hypothesis; the published values stay in the source data).",
  tally_note = "Yes: the two largest residuals are the block-3 plots of A and B (−1.12, +1.30)", finding = "Swapping the two yields cuts the error mean square from 0.439 to 0.182 and makes the variety effect significant.",
  tt = rbind(c("Largest residuals of dry ~ block + gen", "Block 3, varieties A and B", "A: −1.121 kg, B: +1.304 kg (all the other residuals are smaller than 0.9 in absolute value)", "Yes"),
                c("Published values: variety effect", "(sensitivity analysis)", "F = 2.74, p = 0.059", "Yes"),
                c("After the swap: variety effect", "(sensitivity analysis)", "F = 10.83, p = 0.0001; error MS 0.439 → 0.182", "Yes")),
  ins = c("One possible label swap in a single block moves the variety test from not significant (p = 0.059) to highly significant (p = 0.0001): the conclusion of a small trial can hinge on two plots.",
          "A swap is only a hypothesis (the residuals are consistent with it, they do not prove it); the right action is to check the field records, and to report both analyses.",
          "Blocks explain little (p = 0.70 and 0.36): with 15 residual df each plot matters."),
  analyses = c("Ryder1981_groundnut_dry_yield_published", "Ryder1981_groundnut_dry_yield_block3_swapped")),
 p27 = list(num = "27", who = "Gilmour et al.", year = 1997, journal = "Journal of Agricultural, Biological, and Environmental Statistics", design = "rcbd", field = "Agriculture", tally = "partly",
  cite = "Gilmour, Cullis & Verbyla (1997). Journal of Agricultural, Biological, and Environmental Statistics. https://doi.org/10.2307/1400446", url = "https://doi.org/10.2307/1400446",
  extra_links = "Plot-level CSV: https://vincentarelbundock.github.io/Rdatasets/csv/agridat/gilmour.serpentine.csv; data dictionary: https://search.r-project.org/CRAN/refmans/agridat/html/gilmour.serpentine.html",
  title = "Wheat variety yields and a serpentine field pattern", design_txt = "Wheat variety trial with three replicates of 110 plots in a serpentine field (agridat `gilmour.serpentine`, 330 plots with row and column coordinates). Three check varieties are sown twice in each replicate; the other 104 varieties occur once in each replicate, giving a 104 × 3 RCBD of 312 plots.",
  did = "Proposed a spatial analysis of field trials with a nested sequence of models for the plot errors (the serpentine layout).",
  how = "RCBD page, on the 104 varieties that appear exactly once in every replicate (the catalog's complete pairs): Response = yield; Treatment = variety; Block = replicate. The row and column coordinates are kept for mapping the residuals, which the page does not do.",
  tally_note = "RCBD done; the file has 107 distinct varieties, not the 108 of the catalog, and the residual checks fail", finding = "The varieties differ (p = 0.027), but the residuals are dependent and heteroscedastic: the spatial pattern the paper models.",
  tt = rbind(c("Plots in the file", "330", "330", "Yes"),
                c("Varieties", "108", "107 distinct (3 checks twice per replicate, 104 once)", "No"),
                c("Replicates", "3", "3, 110 plots each", "Yes"),
                c("Complete pairs for the simple RCBD", "One plot per variety per replicate", "104 varieties, 312 plots; error df 206", "Yes")),
  ins = c("The simple RCBD finds a variety effect (F = 1.38, p = 0.027) but a very large replicate effect (F = 91.7), and the app's checks flag non-constant variance and dependence between neighbouring plots (Breusch-Godfrey p < 0.0001): the layout has field structure that the replicate blocks do not remove.",
          "The count differs from the catalog: the CSV has 107 distinct variety names, of which three (TINCURRIN, VF655, WW1477) are checks sown twice per replicate; with the catalog's 108 the file would have one more variety.",
          "In the independent check the mean residual of the 15 field columns runs from −101 to +109 with no linear trend (r = −0.02 with the column, 0.08 with the row): a pattern for a spatial model, not for a straight-line trend, to describe."),
  analyses = "Gilmour1997_wheat_yield_RCBD"),
 p28 = list(num = "28", who = "Chadha et al.", year = 2022, journal = "Journal of Manufacturing and Materials Processing", design = "twok", field = "Manufacturing & electronics", tally = "partly",
  cite = "Chadha, James, Jasiuk & Patterson (2022). Journal of Manufacturing and Materials Processing, 6(5), 103. https://www.mdpi.com/2504-4494/6/5/103", url = "https://www.mdpi.com/2504-4494/6/5/103", extra_links = "",
  title = "Strength of printed patches on cracked ABS bars", design_txt = "Replicated 2^3 factorial: print speed (10, 50 mm/s), raster angle (0/90°, 45/135°), deposition temperature (220, 240 °C); two specimens at each of the eight settings (16 specimens, Tables 2 and 3); responses = force at failure (N) and maximum displacement (mm). The published control means are outside the factorial.",
  did = "Printed patches on cracked ABS bars, tested them to failure, and analysed the effect of the printing parameters with a full factorial (Table 4 uses a Box-Cox transformed response).",
  how = "2^k Factorial page. Response = force at failure; Factor A, B, C = print speed, raster angle, deposition temperature. The repeats give 8 df of pure error.",
  tally_note = "Raw-scale means and pure error yes; the paper's Table 4 p-values (Box-Cox scale) are not reproduced", finding = "Print speed, deposition temperature and their interaction are significant on the raw scale.",
  tt = rbind(c("Mean force at 10 mm/s", "2122.50 N", "2122.50 N", "Yes"),
                c("Mean force at 50 mm/s", "1843.25 N", "1843.25 N", "Yes"),
                c("Pure error, force at failure", "21,382 N² on 8 df", "21,382 N² on 8 df", "Yes"),
                c("Table 4 p-values", "Need the paper's Box-Cox transform", "Not reproduced (raw scale)", "Not done")),
  ins = c("On the raw scale the speed × temperature interaction (F = 95.2) is large: raising the print speed from 10 to 50 mm/s lowers the mean force by about 530 N at 220 °C but by only about 30 N at 240 °C, so the two main effects cannot be read separately.",
          "Raster angle and the other interactions are not significant; only three of the seven effects matter.",
          "The paper's Box-Cox transformation changes the p-values: the transform and its parameter are in the paper and are not part of this raw-scale replication."),
  analyses = "Chadha2022_force_at_failure_2cubed"),
 p29 = list(num = "29", who = "Piepho & Edmondson", year = 2018, journal = "Journal of Agronomy and Crop Science", design = "fact", field = "Agriculture", tally = "yes",
  cite = "Piepho & Edmondson (2018). Journal of Agronomy and Crop Science. https://doi.org/10.1111/jac.12267 (the example dataset is also documented in Mead 1988, Example 12.3)", url = "https://doi.org/10.1111/jac.12267",
  extra_links = "Plot-level CSV: https://vincentarelbundock.github.io/Rdatasets/csv/agridat/mead.turnip.csv; data dictionary: https://search.r-project.org/CRAN/refmans/agridat/html/mead.turnip.html",
  title = "Turnip yield by seeding density and row spacing", design_txt = "5 × 4 factorial in 3 randomized complete blocks, 60 plots (agridat `mead.turnip`): seeding density (0.5, 2, 8, 20, 32) × row spacing (4, 8, 16, 32); response = log yield (the column already holds the log yield).",
  did = "Used the turnip example to discuss how the choice of the response scale and the model for the interaction affects a factorial analysis.",
  how = "Factorial page, RCBD layout. Response = log yield; Factor A = density, Factor B = spacing; Block = block (Treatment and Block columns as in the app).",
  tally_note = "Yes: df 4, 3, 12 and 38", finding = "Density, spacing and their interaction are all significant on the log scale.",
  tt = rbind(c("Density df", "4", "4", "Yes"), c("Spacing df", "3", "3", "Yes"), c("Density × spacing df", "12", "12", "Yes"), c("Error df", "38", "38", "Yes")),
  ins = c("Density dominates (F = 163.7); spacing has a small but significant effect (p = 0.0004) and the interaction is borderline (p = 0.039): the response across spacing differs a little between densities.",
          "One plot has a log yield of exactly 0 (density 0.5, spacing 4); it is the lowest value of the 60 and worth looking at in the residual plots.",
          "The blocks are large (F = 43.6, 2 df): the randomized complete block structure was worth keeping."),
  analyses = "PiephoEdmondson2018_turnip_density_spacing"),
 p30 = list(num = "30", who = "Yates", year = 1935, journal = "Supplement to the Journal of the Royal Statistical Society", design = "split", field = "Agriculture", tally = "yes",
  cite = "Yates, F. (1935). Complex Experiments. Supplement to the Journal of the Royal Statistical Society, 2(2), 181–247. https://academic.oup.com/jrsssb/article/2/2/181/7026418", url = "https://academic.oup.com/jrsssb/article/2/2/181/7026418",
  extra_links = "Plot-level CSV: https://vincentarelbundock.github.io/Rdatasets/csv/agridat/yates.oats.csv; data dictionary: https://search.r-project.org/CRAN/refmans/agridat/html/yates.oats.html",
  title = "Oat grain yields by variety and nitrogen", design_txt = "Split-plot at Rothamsted: 6 blocks, each with three whole plots (the varieties Golden Rain, Marvellous, Victory) split into 4 subplots (nitrogen 0, 0.2, 0.4, 0.6 cwt per acre); 72 subplots (agridat `yates.oats`); response = yield in quarter-pounds per subplot (the `grain` column holds pounds per subplot).",
  did = "Used the oats experiment to explain how complex experiments, in particular split-plot designs, are laid out and analysed with separate whole-plot and subplot errors.",
  how = "Split-Plot page. Response = yield; Factor A = variety (the whole-plot factor); Factor B = nitrogen (subplot); Block = block. Variety is tested against the block × variety error (10 df); nitrogen and the interaction against the subplot error (45 df).",
  tally_note = "Yes: error df 10 and 45", finding = "Nitrogen is highly significant; variety and the variety × nitrogen interaction are not.",
  tt = rbind(c("Whole-plot error df", "10", "10", "Yes"), c("Subplot error df", "45", "45", "Yes"),
                c("Variety (whole plots)", "(no printed values in the catalog)", "F = 1.485, p = 0.272", "Yes"),
                c("Nitrogen and interaction (subplots)", "(no printed values in the catalog)", "F = 37.69, p < 0.0001; interaction F = 0.303, p = 0.932", "Yes")),
  ins = c("Two error terms matter: the variety is judged against the whole-plot error (MS = 601, 10 df) and the nitrogen against the much smaller subplot error (MS = 177, 45 df); using one pooled error would overstate the evidence about the variety.",
          "Nitrogen raises the yield in the same way in all three varieties (interaction p = 0.93), so the nitrogen recommendation does not depend on the variety.",
          "The quarter-pound unit is the unit of Yates: the `grain` column in pounds is the same yield divided by four."),
  analyses = "Yates1935_oats_split_plot"))

# the link file, the README
for (k in names(papers)) { p <- papers[[k]]; dir <- D(k)
  wr(file.path(dir, "paper", "PAPER_LINK.txt"), c(p$cite, paste0("Full text (publisher page; see the journal for the licence): ", p$url), if (nzchar(p$extra_links)) strsplit(p$extra_links, "; ", fixed = TRUE)[[1]]))
  files <- sort(list.files(dir, recursive = TRUE)); files <- files[files != "README.md" & !grepl("^paper/", files)]
  tbl <- c("| Quantity | Paper (catalog) | Ours (app / R) | Tally |", "|---|---|---|---|", apply(p$tt, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
  rd_lines <- c(sprintf("# %s %s", p$num, gsub("_", " ", sub("^[0-9]+_", "", dirs[[k]]))), "",
    sprintf("**Paper.** %s", p$cite), "",
    sprintf("**Licence.** %s", LICENCE), "",
    sprintf("**Design.** %s", p$design_txt), "",
    "## What the paper did", p$did, "",
    sprintf("## How it was replicated in StatDesign Studio (%s)", APP), p$how, "",
    "Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_29_papers_all_datasets.sdproj` in the pack root reloads every dataset.", "",
    "## Do the values tally?", tbl, "", NOTE_SRC, "",
    "## Insights and possible additions", paste0("- ", p$ins), "",
    "## Files in this folder", paste0("- `", files, "`"), "- `paper/PAPER_LINK.txt` (the link to the paper)", "",
    "`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.")
  wr(file.path(dir, "README.md"), rd_lines) }

# the registry entries to paste into R/papers.R
ent <- vapply(names(papers), function(k) { p <- papers[[k]]
  q <- function(x) paste0('"', gsub('"', '\\\\"', x), '"')
  sprintf('  list(num = %s, folder = %s, design = %s, field = %s, tally = %s,\n       title = %s, who = %s, year = %d, journal = %s,\n       tally_note = %s, finding = %s)',
          q(p$num), q(dirs[[k]]), q(p$design), q(p$field), q(p$tally), q(p$title), q(p$who), as.integer(p$year), q(p$journal), q(p$tally_note), q(p$finding)) }, "")
writeLines(paste(ent, collapse = ",\n"), file.path(Sys.getenv("TMPDIR", tempdir()), "paper_meta_16_30.txt"))
cat("Wrote the README files and", length(ent), "registry entries.\n")

# ---------- the project file with every dataset ----------
mk_ds <- function(name, df) list(id = paste0("d", sprintf("%.0f", runif(1, 1e13, 9e13))), name = name, columns = names(df),
  data = lapply(df, function(v) as.character(v)), types = vapply(df, function(v) if (is.numeric(v)) "number" else "category", ""), source = "Pasted", sheet = NULL, file = NULL, notes = list(), ignored = list())
old <- jsonlite::fromJSON(paste(system2("git", c("show", "HEAD:./papers/StatDesign_15_papers_all_datasets.sdproj"), stdout = TRUE), collapse = "\n"), simplifyVector = FALSE)   # the 15-paper project file of the last commit
set.seed(16); new <- list(
  mk_ds("16 Dabdoub (2011) – lentil, complete confounding of ABC", d16c), mk_ds("16 Dabdoub (2011) – lentil, partial confounding (ABC and AC)", d16p),
  mk_ds("17 Ríos et al. (2021) – blocked 2^(6-2) fraction and added runs", d17), mk_ds("18 Meylan et al. (2018) – textured cast iron torque, 2^(4-1)", d18),
  mk_ds("19 Abd-Alrazzaq et al. (2018) – CNC spinning, 2^(6-2) twice", d19), mk_ds("20 Chinloy et al. (1953) – sugar cane, one-third fraction of 3^5", d20),
  mk_ds("21 Shuyi et al. (2002) – optical loss, Graeco-Latin 4×4", d21), mk_ds("22 Huang et al. (2025) – cordierite ceramics, Graeco-Latin 4×4", d22),
  mk_ds("23 Eden & Fisher (1929) – potato, Latin square 1925a", d23a), mk_ds("23 Eden & Fisher (1929) – potato, Latin square 1926a", d23b),
  mk_ds("24 Cochran (1940) – wireworms, Latin square 5×5", d24), mk_ds("26 Ryder (1981) – groundnut RCBD", d26), mk_ds("27 Gilmour et al. (1997) – wheat, RCBD of 104 varieties", d27),
  mk_ds("28 Chadha et al. (2022) – printed ABS patches, 2^3 twice", d28), mk_ds("29 Piepho & Edmondson (2018) – turnip, 5×4 factorial in blocks", d29), mk_ds("30 Yates (1935) – oats, split-plot", d30))
old$datasets <- c(old$datasets, new); old$saved <- SAVED
writeLines(as.character(jsonlite::toJSON(old, auto_unbox = TRUE, null = "null", na = "null", digits = NA)), file.path(P, "StatDesign_29_papers_all_datasets.sdproj"), useBytes = TRUE)
unlink(file.path(P, "StatDesign_15_papers_all_datasets.sdproj"))   # replaced by the 29-paper file
cat("Wrote the project file with", length(old$datasets), "datasets.\n")
