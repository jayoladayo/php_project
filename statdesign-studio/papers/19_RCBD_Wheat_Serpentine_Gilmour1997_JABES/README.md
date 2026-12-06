# 19 RCBD Wheat Serpentine Gilmour1997 JABES

**Paper.** Gilmour, Cullis & Verbyla (1997). Journal of Agricultural, Biological, and Environmental Statistics. https://doi.org/10.2307/1400446

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** Wheat variety trial with three replicates of 110 plots in a serpentine field (agridat `gilmour.serpentine`, 330 plots with row and column coordinates). Three check varieties are sown twice in each replicate; the other 104 varieties occur once in each replicate, giving a 104 × 3 RCBD of 312 plots.

## What the paper did
Proposed a spatial analysis of field trials with a nested sequence of models for the plot errors (the serpentine layout).

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
RCBD page, on the 104 varieties that appear exactly once in every replicate (the catalog's complete pairs): Response = yield; Treatment = variety; Block = replicate. The row and column coordinates are kept for mapping the residuals, which the page does not do.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_24_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Plots in the file | 330 | 330 | Yes |
| Varieties | 108 | 107 distinct (3 checks twice per replicate, 104 once) | No |
| Replicates | 3 | 3, 110 plots each | Yes |
| Complete pairs for the simple RCBD | One plot per variety per replicate | 104 varieties, 312 plots; error df 206 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- The simple RCBD finds a variety effect (F = 1.38, p = 0.027) but a very large replicate effect (F = 91.7), and the app's checks flag non-constant variance and dependence between neighbouring plots (Breusch-Godfrey p < 0.0001): the layout has field structure that the replicate blocks do not remove.
- The count differs from the catalog: the CSV has 107 distinct variety names, of which three (TINCURRIN, VF655, WW1477) are checks sown twice per replicate; with the catalog's 108 the file would have one more variety.
- In the independent check the mean residual of the 15 field columns runs from −101 to +109 with no linear trend (r = −0.02 with the column, 0.08 with the row): a pattern for a spatial model, not for a straight-line trend, to describe.

## Files in this folder
- `analysis/Gilmour1997_verify_RCBD_output.txt`
- `analysis/Gilmour1997_wheat_yield_RCBD.sdsa`
- `analysis/StatDesign_app_output_wheat_yield.txt`
- `data/Gilmour1997_serpentine_all_330_plots.csv`
- `data/Gilmour1997_serpentine_RCBD_104_varieties_312_plots.csv`
- `scripts/Gilmour1997_verify_RCBD.R`
- `source_supplement/gilmour.serpentine.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
