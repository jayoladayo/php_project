# 23 LatinSquare Potato Potash EdenFisher1929 JAgricSci

**Paper.** Eden & Fisher (1929). The Journal of Agricultural Science. https://www.cambridge.org/core/journals/journal-of-agricultural-science/article/abs/studies-in-crop-variation-vi-experiments-on-the-response-of-the-potato-to-potash-and-nitrogen/3D858B32BEDB50DBE2341A9559C86319

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** Two 4 × 4 Latin squares of the qualitative potash trial (agridat `eden.potato`, years 1925a and 1926a, 16 plots each): four potash treatments (M, O, P, S) in rows and columns; response = plot yield. The other trials of the file are not used.

## What the paper did
Studied the response of the potato to potash and nitrogen (Studies in Crop Variation VI); the qualitative potash trial was a Latin square.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Latin Square page. Response = yield; Row, Column = the field rows and columns; Treatment = potash treatment. One analysis for each year (1925a, compared with Table 2; 1926a, compared with Table 4).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_29_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Each treatment once in every row and column (both squares) | Yes | Yes, 1925a and 1926a | Yes |
| 1925a: potash treatment | Table 2 (not in the pack) | F = 120.5, p < 0.0001; columns p = 0.033; rows p = 0.257; residual df 6 | Not compared |
| 1926a: potash treatment | Table 4 (not in the pack) | F = 20.86, p = 0.0014; rows p = 0.0065; columns p = 0.075; residual df 6 | Not compared |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- The treatment effect is strong in both years (F = 120 and 21), so the potash sources differ; what changes between the years is which blocking direction matters (columns in 1925a, rows in 1926a), a reason for using a Latin square instead of a randomized block design.
- With only 6 residual df the F tests are sensitive to a single odd plot; look at the plot-level residuals before reading small differences between sources.
- The year 1925b and the other subsets of the file (the nitrogen trials) are different designs and are not used here.

## Files in this folder
- `analysis/EdenFisher1929_potash_1925a_latin_square.sdsa`
- `analysis/EdenFisher1929_potash_1926a_latin_square.sdsa`
- `analysis/EdenFisher1929_verify_latin_square_output.txt`
- `analysis/StatDesign_app_output_1925a.txt`
- `analysis/StatDesign_app_output_1926a.txt`
- `data/EdenFisher1929_potato_1925a_4x4_latin_square.csv`
- `data/EdenFisher1929_potato_1926a_4x4_latin_square.csv`
- `scripts/EdenFisher1929_verify_latin_square.R`
- `source_supplement/eden.potato.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
