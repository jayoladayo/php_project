# 08 LatinSquare Wireworms Cochran1940 AnnMathStat

**Paper.** Cochran, W. G. (1940). The Annals of Mathematical Statistics. https://www.jstor.org/stable/2235680 (the same dataset is documented in connection with Cochran 1938 and Snee 1980)

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** 5 × 5 Latin square, 25 plots (agridat `cochran.wireworms`): row and column blocks, five fumigant treatments (K, M, N, O, P); response = wireworm count.

## What the paper did
Discussed the analysis of counts (variance-stabilising transformations) and the wireworm experiment is the standard example of a Latin square count data set.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Latin Square page. Response = the count (and sqrt(count + 1) in the second analysis); Row, Column = the field rows and columns; Treatment = fumigant. The square has 12 residual df.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Residual df of the 5 × 5 square | 12 | 12 | Yes |
| Raw counts: treatment | (compare with sqrt) | F = 2.90, p = 0.068 | Yes |
| sqrt(count + 1): treatment | (compare with raw) | F = 4.41, p = 0.020 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- The decision at 5 % changes with the scale: not significant on the raw counts (p = 0.068), significant after the square-root transform (p = 0.020). Counts have a variance that grows with the mean, so the transformed scale is the one whose assumptions are closer to being met.
- The Poisson model with row and column effects (extension in the catalog) is run in the independent check as an analysis of deviance.
- On both Gaussian scales the row and column effects are not significant, but in the Poisson analysis of deviance the rows are (p = 0.0035) as well as the treatments (p < 0.0001): the model matters as much as the scale.

## Files in this folder
- `analysis/Cochran1940_verify_latin_square_output.txt`
- `analysis/Cochran1940_wireworms_raw_counts.sdsa`
- `analysis/Cochran1940_wireworms_sqrt_counts.sdsa`
- `analysis/StatDesign_app_output_raw_counts.txt`
- `analysis/StatDesign_app_output_sqrt_counts.txt`
- `data/Cochran1940_wireworms_5x5_latin_square.csv`
- `scripts/Cochran1940_verify_latin_square.R`
- `source_supplement/cochran.wireworms.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
