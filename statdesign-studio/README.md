# StatDesign Studio

A no-code R Shiny app for the KFUPM Experimental Design course.

## Run it on your computer

1. Install R (4.2 or newer) and RStudio.
2. In the R console, install the packages once:

   ```r
   install.packages(c("shiny", "bslib", "readxl", "DT", "rhandsontable",
                      "ggplot2", "car", "lmtest", "nortest", "emmeans",
                      "multcomp", "writexl", "jsonlite", "rsconnect", "coin",
                      "officer", "flextable", "gridExtra", "png", "base64enc",
                      "curl", "promises", "later", "commonmark"))
   ```

3. Open `app.R` in RStudio and click **Run App**, or run `shiny::runApp("path/to/statdesign-studio")`.

`sample-data/fertilizer_trial.xlsx` is a test workbook with three sheets. Season 2 has a "49 kg" cell so you can see the data health fix.

## What is in stage 1

> Stages 1 to 3 describe the first version. Since stage 9 the analysis pages follow the five-step process described under "What is new in stage 9"; the result tabs and the R code tab below were replaced.

- App shell in KFUPM colours, light and dark mode, page search, save and open project.
- Data Studio: Excel and CSV upload with a sheet picker, header and skip-row options, missing value codes, automatic delimiter and decimal detection; typing and editing in a grid; pasting from Excel; class examples; data health checks with one-click fixes; column types.
- CRD, RCBD, Latin Square and Graeco-Latin Square: choose data, map columns to roles (numeric codes become categories), design check with layout preview, context and display names, level labels with colours and order, Dunnett control, α, confidence level, post-hoc choices, assumption handling, hypotheses.

## What is in stage 2

Press **Run analysis** on any of CRD, RCBD, Latin square or Graeco-Latin square to get seven result tabs:

- **Summary**: plain-English conclusion, key numbers, means chart with grouping letters, assumption scorecard, the decision made three ways, and a paragraph you can copy.
- **Explore**: box plots, a summary table, and a block profile (RCBD) or the square as laid out (LSD/GLSD).
- **ANOVA**: full table with F critical and partial eta squared, fit statistics, relative efficiency, and the p-value, rejection-region and confidence-interval methods.
- **Assumptions**: Shapiro-Wilk and Anderson-Darling (normality), Breusch-Pagan (constant variance of the residuals), Durbin-Watson and Breusch-Godfrey (independence), with QQ, residual and run-order plots. The CRD page also shows Levene and Bartlett as a separate check of the equal variances of the groups.
- **Post-hoc**: Tukey, Fisher LSD, Bonferroni, Scheffé and Dunnett with intervals, letters and a side-by-side comparison.
- **Non-parametric**: Kruskal-Wallis (CRD), Friedman and Quade (RCBD), or Quade's test (LSD/GLSD, followed by Dunn's test with Holm adjustment or the Wilcoxon rank-sum test with Bonferroni adjustment), with post-hoc tests. In automatic mode it becomes the recommended result when normality or equal variance fails.
- **R code**: a script that reproduces every number, ready to run in R.

Every chart downloads as PNG and every table downloads together as one Excel file.

## What is in stage 3

- **Test Advisor**: answer up to five questions (goal, number of groups, pairing, grouping, response type) and get the recommended analysis with the reasons, what it will run, and alternatives. One click opens that page with the right settings.
- **Descriptive statistics**: n, missing, mean, median, mode, min, max, range, quartiles, IQR, any percentile, variance, SD, standard error, CV, skewness, kurtosis, Shapiro-Wilk and outliers; histogram with normal curve, box plot (by group), QQ plot, stem-and-leaf; scatter plot with covariance and Pearson, Spearman and Kendall correlations; correlation heat map.
- **One sample**: t-test, z-test (when σ is known), Wilcoxon signed-rank and sign test.
- **Two samples**: independent (F test and Levene for variances, pooled and Welch t-tests, z-test, Mann-Whitney U) or paired (paired t-test, Wilcoxon signed-rank, sign test). Data can be stacked (response + group) or one column per sample; paired data can be matched by a Pair ID column.
- **k samples**: one-way ANOVA, Welch ANOVA and Kruskal-Wallis, with Levene and Bartlett tests and Tukey, Games-Howell and Dunn post-hoc comparisons.

In automatic mode each page recommends the test whose assumptions hold and explains why. Every page shows the R code, which follows the class script "One, Two & K Samples Analysis". One fix: the class script writes `wilcox.test(..., m = 25)`; R ignores `m`, so that line tests against 0. The generated code uses `mu =`.

## What is in stage 4

- **Design Planner**: choose CRD, RCBD, Latin or Graeco-Latin, name the treatments (and the Greek factor, rows and columns), set a seed and randomise. You get a colour-coded field layout with a validity check, the error df, a power estimate from a difference and SD you enter, a field map PDF and an Excel data sheet with an empty response column to fill in.
- **Report**: every results page has a **Pin to report** button. Pinned tables, charts and interpretations are snapshots, so rerunning an analysis does not change them. Reorder them by dragging, add notes and headings, pick a template (Lab report, Thesis, Brief) and download Word, PDF, HTML or Excel. The appendix holds each dataset's notes and the R code.
- **Learn**: eleven short guides (descriptive statistics, one, two and k sample tests, CRD, RCBD, Latin, Graeco-Latin, assumption checks, post-hoc tests, three ways to decide), each with when to use it, the model, the assumptions and their fallbacks, a worked class example, and a button that opens that example in the app.

## What is in stage 6

**Problem Sets** (sidebar, under Practice): 30 exercises from the course problem sheets, each with its full statement and complete dataset, solved with the step-by-step hypothesis-testing process taught in the course.

- **Grouped by chapter** (tabs Chapter 2, Chapter 3, Custom Problem) and then in collapsible categories:
  - Chapter 2: **One sample**, **Two sample** and **K sample**, each split into **Parametric** and **Non-parametric** (two-sample problems also say independent or paired). Chapter 2 has no k-sample problem; that group points to Chapter 3.
  - Chapter 3 (all completely randomized designs): **Parametric** and **Non-parametric**.
  - A Chapter 2 problem is parametric or non-parametric by the rule step 4 uses: the population is stated to be normal, or the Shapiro-Wilk test finds no evidence against normality, or every sample has n ≥ 30 (2.32 fails normality and is non-parametric). A Chapter 3 problem is non-parametric when an assumption check after the ANOVA fails (for example 3.10, 3.32), so it ends with Kruskal-Wallis.
- **One- and two-sample problems (Chapter 2): 6 steps**, each a tab with Back and Next buttons:
  1. **Problem & data**: the question and the data as printed.
  2. **Hypotheses**: H0 and H1 in words, suggested from the question (type of alternative and hypothesised value included) and editable; μ for parametric tests, η (median) for non-parametric tests.
  3. **Significance level**: α from the question when it states one (else 0.05), editable; the confidence level is 1 − α.
  4. **Information available**: what is known (response, number and size of samples, independent or paired, σ known or not, stated normality) and the data again. One sample: the normality check (Shapiro-Wilk, QQ plot). Two samples: the independence check first (Breusch-Godfrey), then normality and, for independent samples with unknown σ1 and σ2, equal variances (when both σ are known the z-test uses them, so no equal-variance test is run). The result is the parametric or non-parametric choice with the suggested test; the test type, a known σ and the equal-variance assumption are editable.
  5. **Test**: the suggested test (one-sample t or z, χ² on a variance, pooled or Welch t, two-sample z, paired t, or the rank tests: Wilcoxon signed-rank, sign test, Mann-Whitney), changeable, with a **Run test** button, the statistic worked out with the numbers and the result table.
  6. **Decision**: reject or fail to reject H0, by the rejection region, the confidence interval and the p-value, each with its plot, and the conclusion in the words of H1. This is the last step.
- **Single-factor problems (Chapter 3): the parametric process runs to the end first, then starts again for the non-parametric test only if an assumption fails.**
  - *Phase 1, parametric (one-way ANOVA):*
    1. **Problem & data**.
    2. **Hypotheses**: about the population means μ only.
    3. **Significance level**.
    4. **Information available**: the facts and the data again, and the **equal variances of the groups** (Levene or Bartlett, the student's choice): equal → one-way ANOVA, unequal → Welch ANOVA. The other assumptions are checked after the test, and the page shows the workflow.
    5. **Test**: the CRD ANOVA (or Welch ANOVA), with the ANOVA table.
    6. **Decision**: by the rejection region, the Tukey (or Games-Howell) intervals and the p-value.
    7. **Post-hoc** (only when H0 is rejected): Tukey HSD, Fisher LSD, Bonferroni or Scheffé (Games-Howell after Welch ANOVA), with grouping letters and an interval plot. Dunnett's test is offered, and suggested, only when the problem names a control group (3.10: Sham).
    8. **Assumption checks** (on the ANOVA residuals): normality (Shapiro-Wilk, Anderson-Darling, QQ plot), independence (Breusch-Godfrey, residuals in order) and constant variance of the residuals (Breusch-Pagan, residuals versus fitted; not required after Welch ANOVA). If all pass, the analysis ends with the ANOVA conclusion.
  - *Phase 2, non-parametric (Kruskal-Wallis), only when an assumption fails.* The page names the failed assumption(s) and the process starts again from step 2:
    2. **Hypotheses**: now about the population medians η, suggested and editable.
    3. **Significance level**: the same α as phase 1.
    4. **Information available**: the facts, a summary of the assumption checks, the data, and why the Kruskal-Wallis test is used.
    5. **Kruskal-Wallis test**: the H statistic with the tie correction and a rank table.
    6. **Decision**: by the rejection region and the p-value.
    7. **Post-hoc** (only when H0 is rejected): Dunn's test, and the final conclusion.
  - The stepper shows the phase in progress in full and folds the other one to its dots; phase 2 stays greyed out unless an assumption fails.
- **Custom Problem**: write or paste a statement, paste, type or upload the data (or start from a class example), stack wide tables, and say which column is the response, the group (treatment) and, for paired data or a block design, the block or pair ID; for a Latin square the row and column (and the Greek letter for a Graeco-Latin square). If the problem names a control group, choose it to enable Dunnett's test. Block designs and squares follow the Chapter 4 steps. **Copy to Custom Problem** copies any exercise into the editor.
- The page remembers each problem's step, hypotheses, α and test, so returning to the list loses nothing. **Pin to report** sends the hypotheses, test result, decision and post-hoc table to the Report builder.

The problem sheets supplied are Montgomery Chapter 2 (Simple Comparative Experiments), Chapter 3 (Experiments with a Single Factor) and Chapter 4 (Randomized Blocks, Latin Squares, and Related Designs). The tests are the course's own (the same engine as the One, Two and k sample pages).

## What is in stage 7

- **Categories and filters in Problem Sets.** The chapter tabs stay (Chapter 2, Chapter 3, Chapter 4, Custom Problem). Inside a chapter, filter by **problem type** (one sample, two sample independent or paired, k sample, RCBD, Latin square, Graeco-Latin square, BIBD), **test type** (parametric or non-parametric) and **post-hoc** (Tukey HSD, Fisher LSD, Dunnett, Games-Howell, Dunn, Nemenyi, none), and group the problems by any of these. Every card shows its problem type, test type, test and post-hoc as chips.
- **Chapter 4 (23 problems with their data; the two balanced-incomplete-block problems 4.45 and 4.47 were removed because the course does not cover BIBD)**: 4.8, 4.9, 4.10, 4.11, 4.12, 4.13, 4.14, 4.15, 4.16, 4.17, 4.18, 4.19, 4.23, 4.24, 4.26, 4.27, 4.28, 4.29, 4.31, 4.34, 4.40, 4.41 and 4.59 (the problems of Section 4.5 that have data and can be solved with the steps). Each follows the same steps as Chapter 3: the ANOVA for the design (RCBD, Latin square or Graeco-Latin square) first, post-hoc if H0 is rejected, then the assumption checks on the residuals. If one fails, the process starts again with the course's rank test: Friedman (then Nemenyi) for an RCBD, and for the squares **Quade's test** (remove the blocking factors, rank the residuals, Kruskal-Wallis statistic with the permutation p-value, then Dunn). Missing values (4.23, 4.24, 4.34) are estimated with the textbook formula and the exact analysis is shown; random blocks (4.29, 4.31) get the block variance component; 4.10, 4.11 and 4.15 show the treatment means against a scaled t distribution.
- **Constant variance of the residuals is the Breusch-Pagan test** in every ANOVA assumption check (Problem Sets, CRD, RCBD, Latin and Graeco-Latin pages, and the k samples page). Levene and Bartlett are kept only to compare the **variances of the groups**, which decides between the one-way ANOVA and the Welch ANOVA.
- **Dunnett's test** is suggested only when the problem names a control group.
- **Home page**: the KFUPM logo, the aim and objectives, and the project team. Clicking a name opens **About the team** (also in the sidebar), with every member's photo, department and role. To change a photo, replace the file in `www/team/` (or set `photo` in `R/mod_team.R`); a member without a photo shows initials.

## What is in stage 8

- **Chapter 5 in Problem Sets (34 problems with their data)**: the factorial exercises of Montgomery's Chapter 5 that come with data: 5.8 to 5.18 (including 5.10, 5.16 and 5.17, which reuse the data of 5.8 and 5.9), 5.20, 5.21, 5.23, 5.24, 5.26 to 5.36, 5.38 and the "replicates as blocks" re-analyses 5.39 to 5.45. Exercises that only give an ANOVA table or ask for a derivation (5.1 to 5.7, 5.19, 5.22, 5.25, 5.46 to 5.52) have no raw data and are not included.
- **The same five-step process, for every effect.** Following the lecturer's Topic 6 notes: a pair of hypotheses for each factor and each interaction (step 2); the factorial ANOVA with an F test for each effect, in a completely randomized layout or in blocks (step 5); a decision for each effect, chosen from a list, with the three methods and an effect plot (step 6); post-hoc comparisons for the significant effects (step 7): Tukey HSD, Fisher LSD, Bonferroni and Scheffé for the levels of a main effect, and **simple effects** (each factor compared within every level of the other) for a significant interaction; then the assumption checks on the residuals (step 8).
- **If an assumption fails**, the process starts again with the rank test of the design, for each effect: **Kruskal-Wallis** (completely randomized layout, with Dunn's test with Holm or Bonferroni adjustment), **Friedman** (blocks, with Nemenyi or Wilcoxon signed-rank with Bonferroni) and **Quade's test** (Latin and Graeco-Latin squares, with Dunn's test with Holm adjustment or the Wilcoxon rank-sum test with Bonferroni adjustment).
- **One observation per combination (5.20, 5.21)**: only the main effects are tested, and the interaction is checked with **Tukey's one-degree-of-freedom test for nonadditivity**.
- **Blocks (5.26 to 5.45)**: the block effect is tested; for the re-analyses that ask for it, the block variance component and the efficiency of blocking against a completely randomized design are shown.
- **Assumption checks for factorial data.** The observations are listed replicate by replicate (every combination once, then the next replicate), which is the natural run order for the independence check. With two replicates in a model that has a term for every combination, the two residuals of a cell are equal and opposite, so the usual Breusch-Pagan test would reject whatever the data; for factorial designs it is run on the fitted values.
- **Custom problems** can be factorial: choose Factor A, Factor B (and Factor C) in the editor.
- **Guided tour (Guided tour button, top of every page).** A box is drawn around each part of the screen, one at a time, with Back and Next (or the arrow keys; Esc closes). It offers a **tour of the page you are on**, a **hands-on walk-through** that does the steps for you (Problem 3.11 on Problem Sets; the class example on the one, two, k sample and design pages) and an **overview of the whole app**. It knows where you are: the stage of an analysis (Data, Map variables, Context & settings, Results) or the step of a Problem Sets problem, and on Problem Sets it explains exactly the step on screen. A first-time visitor sees a small invitation to take the tour.

## What is new in stage 9

- **One process everywhere.** The analysis pages (**One sample, Two samples, k samples, CRD, RCBD, Latin Square, Graeco-Latin Square** and the new **Factorial** page) now run the same five-step process as the Problem Sets on your own data: pick the dataset (from Data Studio, pasted, uploaded or a class example), say which column is which, and follow the steps. Designs with three or more treatments add the post-hoc step and the assumption checks, and restart with the rank test (steps 9 to 14) when an assumption fails. The old four-stage wizard and the generated R script were replaced; Data Studio, the Advisor, Learn and the Report work as before.
- **CRD naming.** Chapter 3 problems and problem 4.59 are typed **CRD**, and the test is named "CRD ANOVA (F test)". Factorial layouts name their ANOVA after the layout (CRD, RCBD, LSD or GLSD ANOVA).
- **BIBD removed.** Problems 4.45 and 4.47 (balanced incomplete blocks) are gone because the course does not cover them; a layout with incomplete blocks gets a clear message instead of an analysis.
- **Quade's test** is the non-parametric test for every Latin and Graeco-Latin square (and factorial squares), with Dunn's test (Holm adjustment) or the Wilcoxon rank-sum test (Bonferroni adjustment) after it.
- **Step 5 test can be changed.** The test that fits the design is selected and marked ★; choose another (for example the rank test) and a note explains whether it suits the data: a warning when the ANOVA assumptions hold and the rank test is chosen, or when the group variances differ and the ordinary ANOVA is chosen.
- **Factorial information page** shows the main-effects plot, the interaction plots and boxplots by treatment combination.
- **Download solution (PDF)** at the end of every analysis (problems and analysis pages), offered only once the student has been through the steps: the statement, the data and every step with its numbers, tables and plots.
- **Edit data.** In Problem Sets press **Edit data** on step 1 to change a value, add or delete a row, then **Apply** (the steps restart on your values) or **Reset data**.
- **English and Arabic.** The button at the top switches the menus, instructions, step texts, results sentences, tables, chart labels, the guided tour and the Learn guides to Arabic (right-to-left layout and Arabic statistical terms). The PDF solutions and the Word, PDF and HTML reports follow the language chosen. The statements of the textbook problems, the data, your own names and the formulas stay as written. The dictionary is in `R/i18n*.R` (one file per area) and the switch in `www/i18n.js`.

## What is new in stage 12: a redesigned interface

- **Task-led menu.** The sidebar is grouped by what you want to do: Start (Home, Test Advisor, Data Studio), Explore, Compare and Design of experiments (the analyses, tagged **5-step**: every one of them walks through the same five steps), Practice (Problem Sets, Learn) and Tools.
- **A calmer top bar.** Search (press **/**), then icon buttons with tooltips (guided tour, open a shared analysis, language, theme, help) and one primary action, Save project.
- **A new home page.** It leads with the five steps every analysis follows and four ways in (my data, I am not sure which test, practise, learn), then the analyses, your datasets and the class examples; the aim and the team come last.
- **A clearer set-up for every analysis.** Data first (with a one-click way to try the app), what each column is, an optional question folded away, a sticky **Start the 5 steps** button and the five steps listed beside it.
- **The 5-step process is drawn as such.** In every analysis, steps 2 to 6 sit inside a bracket labelled **5-step process** with a progress line; set-up, post-hoc and the assumption checks sit outside it. **Back/Next stay in view** while a long step scrolls (Alt+arrows also work), and the calculation behind a result is folded under "How the statistic is computed".
- **Problem Sets.** A compact filter bar with Group by chips, a result count, a Reset button, and a **Completed / In progress** chip on every problem you have worked on.
- **Quality.** Inter and Poppins type, a consistent spacing, elevation and focus system, motion that respects "reduce motion", a busy bar while the app computes, skip link and landmarks, dark mode and Arabic right-to-left layouts refined, and phone layouts for the steps.
- **Speed.** The ten analysis servers start the first time a page is opened (the first screen no longer waits for all of them), and the classification of the course problems is kept in `data/class_cache.rds` (rebuild it with `Rscript tools/build_class_cache.R` after changing the engine or the problems).

## What is new in stage 13: split-plot designs

- **Chapter 7 in Problem Sets: split-plot designs (4 problems with data).** From Montgomery's Chapter 14, only the strictly split-plot problems that come with data: **14.19** (normalizing steel: temperature is the whole-plot factor, time the subplot factor, four shifts as replicates), **14.20** (paint pigment: mix is the whole-plot factor, application method the subplot factor, three days as replicates), **14.21** (the same data with the mixes random) and **14.26** (the paper-making 2^5 run as a split-plot: A to D whole-plot, E subplot, one observation per combination). The nested problems, the split-split-plot problems (14.22, 14.23) and the true/false items are left out.
- **Confounded 2^k and Fractional Factorial (Montgomery, Chapters 7 and 8).** Two new problem-set tabs, **Confounded 2^k** (22 problems with data: replicates as blocks, two or four blocks with ABC, ABCD, ABCDE, ABD and ABC, ACDE and BCD confounded, partial confounding such as ABC in replicate I and AC in replicate II) and **Fractional** (16 problems with data: half fractions of the Chapter 6 tables with I = ±ABCD or ABCDE, 2^(5-2), 2^(6-3), 2^(6-2), 2^(6-1) and 2^(8-4) designs, replicated or not), and two new pages under Design of experiments with the same five steps: **Confounded 2^k** and **Fractional Factorial**. The confounded effects are found from the Block column (an effect whose contrast is constant inside every block) and left out of the model; the blocks are a line of the ANOVA; partial confounding is estimated from the replicates where an effect is not confounded; the rank fallback is Quade's test on the residuals with the blocks removed. For a fraction the app finds the basic factors, generators, defining relation, resolution and alias sets from the runs, tests each estimable effect (named by its aliases, for example A + BCD), and with no replicate lets you choose the effects that go into the error. Factors beyond E (six to eight factors) are named in an extra box. Problems with no data (proofs, true/false, fold-over and design-only items) are left out. The sidebar subtitle "Experimental design, no code" was removed.
- **Split-Plot analysis page.** A new **Split-Plot** entry under 2^k Factorial in the sidebar (and a home card) analyses the student's own data with the same five steps: Response, two to five factor columns, an optional Block (replicate) column, and a tick-list of which factors are the whole-plot factors (the rest are subplot factors), plus a "whole-plot factor is random" option.
- **Two errors.** The ANOVA has a whole-plot stratum and a subplot stratum. Replicated designs are analysed as `aov(y ~ A * B + Error(block/whole-plot))`: whole-plot factors are tested against the block × whole-plot error, subplot factors and their interactions with the whole-plot factors against the subplot (within) error; with a random whole-plot factor a subplot main effect is tested against its interaction with it. An unreplicated 2^k split-plot (14.26) has no pure error, so in step 4 the student ticks, **in each stratum separately**, the effects that go into that stratum's error (the suggestion is Lenth's rule applied stratum by stratum).
- **Same five steps.** Hypotheses for every effect, α, information (with the effect estimates and Q-Q plots for the 2^k case), the test, the decision for each effect, post-hoc comparisons using the error of the factor's own stratum, the assumption checks and, if one fails, the **rank-transform ANOVA** (the same split-plot analysis on the ranks) with its own hypotheses, decision and post-hoc. Independence is checked on the whole-plot residuals, because the subplots of one whole plot are correlated by design.
- **R script and PDF.** The worked-solution PDF and the R script follow the split-plot layout (`aov` with `Error()` for the replicated designs, contrasts of the coded columns for the 2^k case; the rank-transform restart reuses the same function on the ranks). The Arabic interface, the guided tour and the Ask Professor Riaz notes cover the new page.
- Files: `R/problem_split.R` (the split-plot engine and script), plus the `"split"` branches in `R/problem_factorial.R`, `R/problem_engine.R`, `R/problem_blocks.R` and `R/mod_problems.R`.

## What is new in stage 11

- **You choose which effects go into the error (2^k, no replicate).** For the problems and analyses with one observation per combination, step 2 now states the hypotheses of **every** main effect and interaction, and step 4 has a tick-list **Which effects go into the error?** under the two plots. The ticks start from the plots' suggestion (the effects that sit with the small ones, by Lenth's rule); one click uses the plot's suggestion again, another pools all interactions of three or more factors. Only the effects that are not ticked are tested in step 5, against the pooled error (error df = the number ticked); the decision, post-hoc, assumption checks, rank test, R script and solution PDF follow the choice, and it is kept when you share the analysis.
- **Replication category.** Factorial problems are now classified as **Replicated** or **No replicate** (one observation per combination). Chapter 6 opens grouped that way, and a new **Replication** filter (and a "Replication" choice in Group by) shows the 12 problems without replicates: 6.26, 6.30, 6.32, 6.35, 6.35e, 6.39, 6.40, 6.42, 6.43, 6.44, 6.51 and 6.52. Each card also carries a chip. The filter appears for the chapters that hold factorial problems (5 and 6).
- **2^k Factorial analysis page.** A new **2^k Factorial** entry under Design of experiments (sidebar and home page) analyses the student's own two-level data with the same five steps: Response plus two to five factor columns, each with exactly two levels; replicated, or with one observation per combination (pooled error). A factor with more than two levels is refused with a message pointing to the Factorial page. It has the guided tour, the R script, the PDF and share/open like the other analysis pages.
- **Chapter 6 in Problem Sets: the 2^k factorial design (28 problems with their data).** All the exercises of Montgomery's Chapter 6 that come with data in the problem sheet: 6.5, 6.9, 6.11 to 6.14, 6.16, 6.19, 6.24 to 6.26, 6.28, 6.30, 6.32, 6.34, 6.35 (molecular weight and viscosity), 6.39, 6.40, 6.42 to 6.44, 6.46 (the four responses, as 6.46a, c, e and g), 6.51 and 6.52. They follow the same five steps as the factorial problems of Chapter 5, with two to five factors:
  - **Replicated designs** (6.5, 6.9, 6.11 to 6.14, 6.16, 6.19, 6.24, 6.25, 6.28, 6.34, 6.46): every main effect and interaction is tested against the pure error.
  - **Unreplicated designs** (one observation per combination: 6.26, 6.30, 6.32, 6.35, 6.39, 6.40, 6.42 to 6.44, 6.51, 6.52): there is no pure error, so the **three-factor and higher interactions are pooled into the error** and every main effect and two-factor interaction is tested against it (the usual practice for an unreplicated 2^k design).
  - **Effect estimates and the normal probability plot of the effects** (with Lenth's rule to label the effects that stand out) appear in step 4 for every two-level design, and in the solution PDF.
  - Factorial analysis now handles **up to five factors** (roles Factor D and Factor E in custom problems and on the Factorial page), including the rank-test restart, the post-hoc (simple effects), the R script and the solution PDF.
  - Not included: the exercises that need centre points (6.10, 6.27, 6.31, 6.37, 6.41, 6.45) or the data of the book's Example 6.2 (6.29, 6.37, 6.38), because the sheet does not contain that data; the centre runs of 6.35 and 6.52 are not used.

## What is new in stage 10

- **R script.** At the **end of every analysis** (the last step, under "End of the analysis") you find **Download solution (PDF)** and **R script**. The R script writes the worked solution as a script you can run top to bottom: the data, then steps 1 to 8 (hypotheses, α, information, test, decision, post-hoc, assumption checks) and, when an assumption fails, the rank test (steps 9 to 14). It follows your choices (the test chosen in step 5, α, the alternative, the post-hoc method, edited data) and uses base R and `lmtest`. The small helper functions it needs (Tukey-Kramer, Dunn, Games-Howell, Nemenyi, Scheffé, Levene) are written inside the script, so there is nothing else to install. For all 87 problems the script gives the same p-values as the app (tested).
- **Share an analysis.** **Share analysis** (problem header and every analysis page) opens a box with your name and a note for the lecturer, a **Download file** button (`.sdsa`) and a text code to copy. **Open shared analysis** (top bar) takes the file or the code, opens the right page at the step the student had reached, with their data (including edited values), settings, wording of the hypotheses, test and post-hoc, and then recomputes the results and tells you whether they are identical to those in the file. The box also gives a **share link** (the address of the app plus `#share=code`): whoever opens it lands on the same analysis, with no file and no menu to find. The same information is available as a text code that can be pasted into a chat or an email. Files do not need the internet or an account; nothing is stored on the server.

## What is new in stage 25: a quieter interface
- **Home is a launcher:** the hero (two buttons, the 5 steps by name) and three groups of tiles (Start, Designs, Tests), each an icon and a name. The long cards, chips, banners, dataset list, class examples and project sections were removed: the same content lives in Data Studio (class examples), About the team and the sidebar.
- **Page headers lost their taglines** (Data Studio, Problem Sets, Paper Replications, Learn, Planner, Report, About the team, Test Advisor, the design pages and the custom-problem editor), and the design set-up pages lost their helper lines and the "You will be guided through" strip. The Case Lab cards lost the tagline and the design route; the passport and badges captions were cut.
- **Second pass:** the step descriptions under each of the 14 step titles, the chapter blurbs, the export helper lines, the Data Studio helper lines and its duplicate start card and header button, and the Planner and Report helper lines were removed. The statistical explanations inside the steps (what a test shows, how to read a plot) stay: they are the teaching content.
- Dead code removed: the home dataset list and class-example handlers, the two home banners, the team home card and the step strip/list helpers. Arabic strings follow the new labels.

- Third pass: Test Advisor (question subtitles, option descriptions, hints, tip), Paper Replications (step subtitles, group and design blurbs, tile subtext), Problem Sets (group blurbs) and Descriptive statistics empty states no longer carry helper text.
- Fourth pass: analysis steps lose their how-to-read paragraphs (effect definitions, plot guides, share/edit instructions, factor-pick hints, calculation captions, empty-result prompts). Interpretations of results, warnings and decisions stay.

- **Case Lab progress is signed:** answers and hints are held by the server and stored in the browser as a signed token; XP, rank and badges are derived from it, so editing the stored data no longer changes them.

- **Home shows the team:** a Team strip under Tests (photo and name for each member, each opening About the team).

## What is new in stage 24: the Case Lab
- **A new page, Case Lab** (sidebar, Practice, between Problem Sets and Paper Replications; also a banner on the home page). Five practical cases, three from Industrial & Systems Engineering (Zero-Defect Reflow, The Pick-Path Showdown, Cutting-Edge Tool Life) and two from Statistics (The Potency Detective, The Drought Trial). Each case has a situation, a stakeholder, an objective and three missions (15 missions, 15 saved analyses).
- **Designs crossed:** fractional factorial 2^(5-1), replicated 2^3, RCBD, Latin square (twice, in a warehouse and in a field), Graeco-Latin square, two samples (Mann-Whitney), split-plot, confounded 2^3, one-sample variance, one sample, k samples (Welch), two-factor factorial (CRD), factorial in blocks, and paired samples. The Statistics cases do not repeat a design. A "design passport" lights up the designs the student has used.
- **Each mission:** the problem as a PhD-level statement, its data (preview, CSV, Open in Data Studio), the saved analysis re-run live on this version of the app ("Identical to the saved analysis"), **Solve it in the 5 steps** (opens the matching design page with a bar back to the case), three checkpoint questions, an optional hint and an expert reading that unlocks when the checkpoints are answered.
- **Game layer:** XP (10 for a first-try answer, 4 for a later one, a mission bonus, a case bonus, -5 per hint), five ranks (Apprentice to Professor), eight badges, a design passport, confetti and toasts. The progress is held by the server and stored in the browser as a signed token (see Handover), with a Reset button. The checkpoint answers are checked on the server, so the answer key never travels with the page.
- **Data:** simulated (seeded) from a documented model by `tools/build_cases.R`; the companies and people are fictional and every page says so. Re-run the script to regenerate `cases/` (data CSV, `.sdsa` analyses and the app's text output). The curated content (stories, questions, readings) is in `R/cases.R`; the quoted numbers were checked against the app's output.
- Files: `R/cases.R`, `R/mod_cases.R`, `www/cases.css`, `www/cases.js`, `cases/`, `tools/build_cases.R`.

- **Review fixes (Case Lab):** a wrong answer no longer reveals the key, invalid inputs are rejected, the answer key is balanced over A to D, quoted numbers were rechecked, the checkpoints open once the student has run the analysis (self-declared, with an unlock button), Arabic strings were added for XP and ranks, and the console error caused by the data-grid number locales was removed.

## What is new in stage 23: read the papers inside the app
- **Read the paper.** 19 of the 26 papers now carry their PDF (`papers/<paper>/paper/`). On a paper's page, **Read the paper** (top right, in step 1 and next to each PDF in step 6) opens a reader over the page: page number and arrows, zoom (50 % to 300 %) and fit to width, selectable text, **Open in a new tab** and **Download**. Esc or a click outside closes it and returns you to where you were; on a phone it fills the screen. Cards of papers with a PDF show a green PDF chip. The papers without a PDF (02, 05, 07, 08, 13, 14, 25: paywalled or no source) keep their link button.
- The reader draws the pages with PDF.js (`www/vendor/pdfjs`, Apache-2.0), so it looks the same in every browser and needs no internet. If PDF.js cannot load, the browser's own PDF viewer is used instead.
- Licences: all the added PDFs are open-access articles (CC BY); each paper's README states it.

## What is new in stage 22: papers 04 and 07 removed, three papers added (06, 22, 26), all papers renumbered
- Two papers were taken out of Paper Replications: Maulana et al. 2020 (sweet potato RCBD: the authors' ANOVA only reproduces on the square root of the yield, a transform the paper does not state) and Gilmour et al. 1997 (wheat serpentine RCBD: 107 distinct varieties in the data file, not the 108 the catalog states).
- Three papers from the DOE practice set guide were added and checked against their printed tables: **06** Nwankwo & Onah 2020 (RCBD, bird stocking density; Table 9 reproduced exactly, density not significant, p = 0.25), **22** Khademi et al. 2013 (2^4 in two day-blocks with ABCD confounded; the sums of squares and the four significant effects agree with Table 4, the F ratios differ because the paper's error includes four untabulated centre points, so the verdict is *partly*) and **26** Jones & Nachtsheim 2009 (split-plot steel corrosion; every number of Table 11 reproduced).
- The papers are renumbered 01 to 26 in the order of the design groups; the project file is now `StatDesign_26_papers_all_datasets.sdproj` (28 datasets). The data and saved analyses of the new papers are built by `tools/build_papers_06_22_26.R`.

## What is new in stage 18: papers 03, 17 and 18 removed, a new paper 24, the rest renumbered

- Three papers were taken out of Paper Replications: the LVT milling Latin square (Zhu et al. 2019), the sugarcane one-third fraction (Chinloy et al. 1953) and the optical-loss Graeco-Latin square (Shuyi et al. 2002). Their folders, registry entries and datasets are gone, the remaining papers are renumbered 01 to 23 (the folder names, the READMEs and the first line of every check script follow), and the project file is now `StatDesign_26_papers_all_datasets.sdproj` (26 datasets). The stage 15 to 17 sections below keep the numbers of their day: the Karevan paper of stage 17 is now paper 23.
- New paper 24: Dornelles, Rodrigues da Silva & Lerman (2021), *Optimization of the Shaft Machining Process Using 2k Factorial Design* (IEOM Conference, Sao Paulo), a 2^3 factorial in two blocks of the shaft shape error. Every sum of squares, F and p of its Table 3 reproduces (verdict **Values tally**). Build script: `tools/build_papers_23_24_data.R` (formerly `build_paper_26_data.R`).
- A second paper was supplied (Esen et al. 2016, motor selection with a 2^k design, IFAC-PapersOnLine) but it was not added: it prints no response values (only the test points and plots), so there is nothing to run in the app or to tally.

## What is new in stage 17: paper 26 (Karevan 2018) in Paper Replications

- One more paper, supplied by the group as a PDF: Karevan (2018), *Analyze the Effect of the Maintenance Activities on the Internet Sustainability by Using 2k Factorial Experiment Design* (Journal of Modern Processes in Manufacturing and Production 7(2)), a replicated 2^3 factorial of maintenance counts at an internet service provider. Folder `papers/26_2k_Maintenance_Internet_Sustainability_Karevan2018_JMPM` (data from Table 1, the saved analysis, the base-R check, the paper PDF). The project file is now `StatDesign_26_papers_all_datasets.sdproj` (28 datasets).
- Verdict **Values tally partly**: Tables 2 and 3 (cell sums, every sum of squares, F ratios, error 50.25 on 24 df, decision) reproduce exactly from Table 1, but the means plotted in Figures 2 to 7 do not match the Table 1 data (the plots have a grand mean of 8.0, the data 8.97).
- Build scripts: `tools/build_paper_26_data.R` (data, analysis, app output).

## What is new in stage 16: four papers removed and the rest renumbered

- Four papers were taken out of Paper Replications: the pervious concrete Latin square (Lu et al. 2025), the bond strength k-sample paper (Adawi et al. 2024), the CNC spinning fraction (Abd-Alrazzaq et al. 2018) and the potato potash Latin squares (Eden & Fisher 1929). Their folders, registry entries and datasets are gone and the remaining **25 papers are numbered 01 to 25** with no gaps (folders, README titles, `PAPER_META`, the project file `papers/StatDesign_26_papers_all_datasets.sdproj` with 27 datasets, and the notes of `papers/README.md`). Nothing else in the app was changed. The two build scripts in `tools/` are the historical builders of the packs under their old numbers and were left as they were.

## What is new in stage 15: ten more papers (14 to 25) in Paper Replications

- **Practice-catalog papers added** (now numbered 14 to 25): **14** Dabdoub 2011 (confounded 2^3, complete and partial confounding), **15** Ríos et al. 2021 (blocked 2^(6-2) and the rank gain from added runs, 4 to 7), **16** Meylan et al. 2018 (2^(4-1), AB = CD, F(1, 3) = 16.96, p = 0.0259), **17** Chinloy et al. 1953 (one-third fraction of 3^5), **18** Shuyi et al. 2002 and **19** Huang et al. 2025 (Graeco-Latin 4 × 4), **20** Cochran 1940 (Latin square), **21** Ryder 1981 (groundnut RCBD and the suspected label swap), **22** Gilmour et al. 1997 (wheat, 104 varieties in 3 replicates), **23** Chadha et al. 2022 (replicated 2^3), **24** Piepho & Edmondson 2018 (turnip 5 × 4 factorial in blocks), **25** Yates 1935 (oats split-plot, error df 10 and 45).
- **Three new designs in the design bar**: *Confounded 2^k*, *Fractional Factorial* and *Split-Plot*; the saved analyses open on those pages. Every pack has the same layout as 01 to 13 (`data/`, `analysis/` with the `.sdsa` and the app's text output, `scripts/` with a base-R independent check and its printed output, `paper/PAPER_LINK.txt`, `README.md`).
- **Checked against the catalog**: the serpentine file of paper 22 has 107 distinct varieties (the catalog says 108); the total sum of squares of paper 18 is 20.33 against the printed 68.666 (as the catalog notes). The paper PDFs were not in the pack, so the tally of 14 to 25 is against the numbers the catalog states. Paper 17 is analysed as the N × P × K factorial because the pages do not fit blocks of a three-level fraction; its Table 6 model is fitted in the R check.

## What is new in stage 14: confirmation papers (09 to 13) in Paper Replications

- **Five confirmation papers added**, from the group's confirmation results: **09** Uddin et al. 2023 (one-sample t-test of groundwater pH against 8.5, t = −9.52 reproduced), **10** Chacrabati et al. 2013 (CRD, F = 30.35), **11** Yadeta 2024 (RCBD, F = 34.72, CV 18.68 % reproduced), **12** Bacharach, Chance & Middleton 1940 (6×6 Latin square, all three F ratios reproduced) and **13** Chan & Asrah 2026 (3×3×3 factorial, whole ANOVA table and total SS 2522.1 reproduced).
- **Two new designs in the design bar**: *One sample* and *CRD / k samples*, and two new fields (*Health & biology*, *Environment*). Papers 10 and 11 publish only summary statistics, so their data are **reconstructions** that reproduce the published means, SEs and CV exactly (stated in each pack and in its saved analysis); 09, 12 and 13 use the authors' own raw data.
- **Each new pack has the same layout** (`data/`, `analysis/` with the `.sdsa` saved analysis and the app's text output, `scripts/`, `README.md`). The independent check of 09 to 13 is a base-R script with its printed output (the earlier packs use Python); where a DOI is known the DOI button opens the paper.

## What is new: Paper Replications

- **Paper Replications** (sidebar, under Practice, next to Problem Sets; also a banner on the home page and in the search): published experiments (now 26) that the group re-created with the app. It is built like the Problem Sets: a design bar (All designs, One sample, CRD / k samples, RCBD, Latin Square, Graeco-Latin Square, Factorial, 2^k Factorial), a search, filters (**Do the values tally?**, **Field**, **Order**), **Group by** (design, verdict, field, none) and a card per paper with its verdict, main finding and number of saved analyses.
- **Each paper is gone through in six steps**, with the stepper and Back/Next of the Problem Sets: **The paper** (citation, what the paper did, design, how it was re-created, at a glance), **Data** (every labelled CSV with a preview, a download and **Open in Data Studio**; the authors' original file), **Analysis in the app**, **Do the values tally?** (the paper's numbers against the app's, with the independent Python check), **Insights** and **Files** (the PDF or its link, data, saved analyses, outputs and scripts, each downloadable).
- **Analysis in the app** runs every saved analysis (`.sdsa`) again on the version of the app that is running and says whether the numbers are **identical to the saved analysis** (all 20 are). It shows the test, the p-value or the number of significant effects, the assumption verdict, the rank test when one is needed and the ANOVA table. **Open in the 5 steps** opens the analysis on its page (RCBD, Latin Square, Graeco-Latin Square, Factorial or 2^k Factorial) through the same route as Open shared analysis, with the paper's data, columns and settings; a **Back to the paper** bar leads back.
- **Load all datasets** puts the data of every paper into Data Studio (the pack's `.sdproj`); **Project file** downloads it.
- Ask Professor Riaz sees the paper and the step on screen; the guided tour and the Arabic interface cover the page (citations, paper texts, data and file names stay as written).
- Files: `papers/` (the replication pack, one folder per paper, unchanged), `R/papers.R` (the registry: design, field and verdict of each paper; everything else is read from the folder), `R/mod_papers.R` (the page), `R/i18n_papers.R`, `www/papers.css`. To add a paper, add its folder to `papers/` (same layout) and one entry to `PAPER_META` in `R/papers.R`.

## Ask Professor Riaz (AI assistant)

The **Ask Professor Riaz** button at the bottom right opens a chat with an AI course assistant. It can see the page you are on: your dataset, your column mapping, and on a results page the ANOVA or test tables, assumption checks, post-hoc tables, the interpretation and the generated R code. Ask it to explain results, check assumptions, walk through the R code line by line, or show you how to use the app. Untick **Let Professor Riaz see my current data and results** in its settings to keep your data private.

### Built-in key (students need no key)

To give every student a working assistant without asking for a key, put your own key on the server:

1. Copy `ai_key.example.txt` to a file named `ai_key.txt` in the same folder as `app.R` (or make `ai_key.txt` hold just the key itself, for a Google Gemini key).
2. Set `RIAZ_PROVIDER` (gemini, openrouter, groq, openai, anthropic or custom), `RIAZ_API_KEY`, and optionally `RIAZ_MODEL` and `RIAZ_SESSION_LIMIT` (questions per student session, default 40; 0 = no limit).
3. Restart the app. The R console prints "Ask Professor Riaz: built-in key loaded …" and Professor Riaz's settings say "Ready to use: no key needed". If the console says no key was found, it also shows the folder the file must be in. A `.Renviron` file works too, and a byte-order mark from Windows Notepad is handled.
4. To publish, run `deploy.R` as usual: it uploads `ai_key.txt` with the app. (If you use RStudio's Publish button instead, make sure `ai_key.txt` is ticked in the file list.) On Posit Connect you can set the same variables under the app's Vars tab instead.

The key stays on the server: it is never sent to the browser, stored in the browser, or written to project files, and `ai_key.txt` is in `.gitignore` so it is never committed. Every student's questions are billed to this key, so use a free-tier service (Google Gemini Flash or Groq) or set a spending limit with your provider. Students can still connect their own key, and switch back to the course service, in the settings.

### Each student's own key

Without a built-in key, each user connects their own AI service in the chat's settings (gear icon):

| Service | Free option | Default model | Get a key |
|---|---|---|---|
| Google Gemini | Yes (Flash, Flash-Lite, Gemma) | newest Flash | aistudio.google.com/apikey |
| OpenRouter | Yes, models marked Free | a free Llama model | openrouter.ai/keys |
| Groq | Yes | llama-3.3-70b-versatile | console.groq.com/keys |
| OpenAI | No | newest mini model | platform.openai.com/api-keys |
| Anthropic Claude | No | claude-opus-5-5 | console.anthropic.com |
| Other (OpenAI-compatible) | Depends | you type it | DeepSeek, Mistral, Together, a local Ollama at `http://localhost:11434/v1`, and others |

After you paste a key, the Model list fills with every chat model that key can use, each marked Free or Paid (OpenRouter's marks come from its own prices; Gemini's follow Google's free tier for Flash, Flash-Lite and Gemma). Pick any model, or type a name. A remembered model that the service has retired is swapped for a current one automatically. **Save and test** sends a one-word test message. The key lives only in that browser session, plus the browser's own storage if you tick **Remember on this device**. It is never written to the server's disk, the logs or the `.sdproj` project file. When the app is online, questions and the shared context go through the app's server to the service you chose. The persona is an AI assistant named after the course lecturer; it says so if asked.

## Publish on shinyapps.io

Open `deploy.R` in RStudio, paste your account name, token and secret from shinyapps.io (Account > Tokens), and press Source. Keep the token private.

## Files

- `R/problems.R`: the Problem Sets exercises and their data (Chapters 2 to 7). `R/problem_engine.R`: the step-by-step process (information available, hypotheses, tests, decision, post-hoc, assumption checks, classification for the filters). `R/problem_blocks.R`: the Chapter 4 designs (RCBD, Latin, Graeco-Latin, BIBD, missing values, Friedman and the rank test on residuals). `R/mod_problems.R`: the Problem Sets page, its categories and filters, its steps and the custom problem editor.

- `R/problem_factorial.R`: the Chapter 5 and 6 factorial designs (hypotheses for each effect, factorial ANOVA with up to five factors, nonadditivity, pooled error for unreplicated 2^k designs, effect estimates and the normal plot of effects, rank tests, simple effects, effect plots). `www/tour.js`: the guided tour.

- `R/problem_split.R`: the Chapter 7 split-plot designs (two errors, stratum-wise pooling for an unreplicated 2^k split-plot, the rank-transform ANOVA, the R script).
- `R/papers.R`, `R/mod_papers.R`, `www/papers.css`: Paper Replications (the papers themselves are in `papers/`).
- `R/mod_team.R`: the team, aim and objectives (home page and About the team). `www/team/`: team photos. `www/kfupm_logo.svg`: the KFUPM logo.

- `R/ai.R`: Ask Professor Riaz (providers, built-in key, non-blocking requests, page context, chat panel). `ai_key.example.txt`: template for the built-in key.

- `R/script_export.R`: the R script of a worked solution. `R/share.R`: sharing and opening an analysis (file and code).
- `R/mod_problems.R`: the five-step process (Problem Sets and, in page mode, every analysis page). `R/solution_pdf.R`: the worked-solution PDF. `R/i18n.R`, `R/i18n_*.R`, `www/i18n.js`: the English/Arabic switch.
- `R/mod_planner.R`: Design Planner. `R/report.R`: pinning and the report exports. `R/mod_learn.R`: Learn guides. `deploy.R`: publish script.

- `R/samples.R`: one, two and k sample tests. `R/mod_compare.R`: their pages. `R/mod_desc.R`: descriptive statistics. `R/mod_advisor.R`: Test Advisor.

- `R/analysis.R`: the statistics engine. `R/plots.R`: charts. `R/results.R`: result text and tables. `R/codegen.R`: the R script.

- `R/cases.R`, `R/mod_cases.R`, `www/cases.js`, `www/cases.css`: the Case Lab (`cases/` holds each case's data and saved analyses; `tools/build_cases.R` rebuilds them).
- `app.R`: layout, navigation, save and open project.
- `R/data_utils.R`: reading files, type detection, data health.
- `R/designs.R`: roles per design and the design checks.
- `R/mod_data_studio.R`, `R/mod_doe.R`, `R/mod_home.R`: pages.
- `R/examples.R`: class datasets from the course scripts.
- `www/app.css`, `www/app.js`: styling and small browser helpers.

## Handover

- Run: `shiny::runApp()` from this folder (R 4.x; packages as in `deploy.R`).
- The built-in AI key goes in `ai_key.txt` (copy `ai_key.example.txt`). The file is not in git; keep it private.
- Checks: `paper_check()` re-runs every saved paper and case analysis and compares it with the saved numbers.
- Case Lab progress: the server keeps the answers and hints and gives the browser an HMAC-signed token (key from `CASELAB_SECRET`, else `.caselab_secret`, created on first run and not in git; set the variable on a host where files do not persist). A token that was edited is refused and the progress starts again. Known limits: a student can keep an old valid token and go back to it, and progress from before this change (`sds_caselab_v1`) is not carried over.
- Known limit: RCBD and k samples appear in more than one case.
