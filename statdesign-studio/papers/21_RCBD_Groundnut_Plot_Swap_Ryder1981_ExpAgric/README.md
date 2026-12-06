# 21 RCBD Groundnut Plot Swap Ryder1981 ExpAgric

**Paper.** Ryder, K. (1981). Experimental Agriculture. https://doi.org/10.1017/S0014479700011601

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** Randomized complete block design, 6 varieties (A to F) in 4 blocks, 24 plots (agridat `ryder.groundnut`); primary response = dry yield (kg/plot); the wet yield and the row/column coordinates are kept in the CSV.

## What the paper did
Analysed a groundnut variety trial in which the dry yields of two plots in block 3 look interchanged.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
RCBD page. Response = dry yield; Treatment = variety; Block = block. Two analyses: the published values, and a copy in which the dry yields of varieties A and B in block 3 are swapped (the swap is a hypothesis; the published values stay in the source data).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_25_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Largest residuals of dry ~ block + gen | Block 3, varieties A and B | A: −1.121 kg, B: +1.304 kg (all the other residuals are smaller than 0.9 in absolute value) | Yes |
| Published values: variety effect | (sensitivity analysis) | F = 2.74, p = 0.059 | Yes |
| After the swap: variety effect | (sensitivity analysis) | F = 10.83, p = 0.0001; error MS 0.439 → 0.182 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- One possible label swap in a single block moves the variety test from not significant (p = 0.059) to highly significant (p = 0.0001): the conclusion of a small trial can hinge on two plots.
- A swap is only a hypothesis (the residuals are consistent with it, they do not prove it); the right action is to check the field records, and to report both analyses.
- Blocks explain little (p = 0.70 and 0.36): with 15 residual df each plot matters.

## Files in this folder
- `analysis/Ryder1981_groundnut_dry_yield_block3_swapped.sdsa`
- `analysis/Ryder1981_groundnut_dry_yield_published.sdsa`
- `analysis/Ryder1981_verify_RCBD_output.txt`
- `analysis/StatDesign_app_output_published.txt`
- `analysis/StatDesign_app_output_swapped.txt`
- `data/Ryder1981_groundnut_24_plots_block3_A_B_swapped_hypothesis.csv`
- `data/Ryder1981_groundnut_24_plots_published.csv`
- `scripts/Ryder1981_verify_RCBD.R`
- `source_supplement/ryder.groundnut.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
