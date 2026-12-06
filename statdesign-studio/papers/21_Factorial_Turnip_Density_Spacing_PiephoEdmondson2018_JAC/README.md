# 21 Factorial Turnip Density Spacing PiephoEdmondson2018 JAC

**Paper.** Piepho & Edmondson (2018). Journal of Agronomy and Crop Science. https://doi.org/10.1111/jac.12267 (the example dataset is also documented in Mead 1988, Example 12.3)

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** 5 × 4 factorial in 3 randomized complete blocks, 60 plots (agridat `mead.turnip`): seeding density (0.5, 2, 8, 20, 32) × row spacing (4, 8, 16, 32); response = log yield (the column already holds the log yield).

## What the paper did
Used the turnip example to discuss how the choice of the response scale and the model for the interaction affects a factorial analysis.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Factorial page, RCBD layout. Response = log yield; Factor A = density, Factor B = spacing; Block = block (Treatment and Block columns as in the app).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_24_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Density df | 4 | 4 | Yes |
| Spacing df | 3 | 3 | Yes |
| Density × spacing df | 12 | 12 | Yes |
| Error df | 38 | 38 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- Density dominates (F = 163.7); spacing has a small but significant effect (p = 0.0004) and the interaction is borderline (p = 0.039): the response across spacing differs a little between densities.
- One plot has a log yield of exactly 0 (density 0.5, spacing 4); it is the lowest value of the 60 and worth looking at in the residual plots.
- The blocks are large (F = 43.6, 2 df): the randomized complete block structure was worth keeping.

## Files in this folder
- `analysis/PiephoEdmondson2018_turnip_density_spacing.sdsa`
- `analysis/PiephoEdmondson2018_verify_factorial_output.txt`
- `analysis/StatDesign_app_output_turnip.txt`
- `data/PiephoEdmondson2018_turnip_60_plots_log_yield.csv`
- `scripts/PiephoEdmondson2018_verify_factorial.R`
- `source_supplement/mead.turnip.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
