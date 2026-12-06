# 14 Confounded Lentil Dry Weight Dabdoub2011 IJSS

**Paper.** Dabdoub, M. A. (2011). Iraqi Journal of Statistical Sciences, 11(2), 163–183. https://doi.org/10.33899/iqjoss.2011.027612

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** 2^3 factorial (A, B, C: planting, herbicide and moisture treatments) in 7 replicates of two blocks of four plots (14 blocks, 56 observations); response = dry weight of lentil (mg per 10 plants). Two layouts of the same observations: ABC confounded in every replicate (complete confounding, Appendix 4) and ABC confounded in replicates 1 to 4 and AC in replicates 5 to 7 (partial confounding, Appendix 6).

## What the paper did
Rearranged the measured observations of an original randomized complete block experiment to demonstrate several block schemes of a 2^3 factorial (complete and partial confounding) and analysed each.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Confounded 2^k page. Response = dry weight; Factor A, B, C = the coded factors (-1, +1); Block = the replicate and block together (14 blocks); the Replicate and Treatment-combination columns are not used. One analysis for each layout.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| ABC confounded in all 7 replicates (complete layout) | Yes | ABC is constant in every block of every replicate (TRUE for R1 to R7) | Yes |
| Estimable factorial contrasts, complete layout | 6 of 7 | 6 (ABC is not estimable); error df = 36 | Yes |
| Partial layout: ABC in R1 to R4, AC in R5 to R7 | Yes | ABC constant in blocks of R1 to R4; AC constant in blocks of R5 to R7 | Yes |
| Estimable factorial contrasts, partial layout | 7 of 7 | 7; error df = 35 | Yes |
| Data correction, Appendix 4, replicate 5 block 2, abc | Printed 8.7, used 2.2 (block total 24.9) | Block total = 24.9 with abc = 2.2 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- The same observations give different estimable contrasts in the two layouts: with complete confounding the ABC interaction is lost in all seven replicates; with partial confounding it is estimated from replicates 5 to 7 (F = 1.96, p = 0.171) and AC from replicates 1 to 4 (p = 0.195), and the error then has 35 df instead of 36 because ABC is estimated.
- Both layouts agree on the substantive result: factor B dominates (F about 6300), then AB, C, BC and A; AC is not significant.
- The 14 block intercepts take 13 df, but the block effect itself is not significant (p = 0.51 and 0.57), so the blocking cost little and gained little here.
- Data trap: in Appendix 4 the printed abc of replicate 5, block 2 is 8.7; the CSV uses 2.2, which agrees with the matching observation in Appendix 6 and gives the printed block total of 24.9.
- The coded factor names A, B and C are kept as in the CSV: the practice catalog does not say which treatment (planting, herbicide, moisture) each letter stands for.

## Files in this folder
- `analysis/Dabdoub2011_lentil_complete_confounding.sdsa`
- `analysis/Dabdoub2011_lentil_partial_confounding.sdsa`
- `analysis/Dabdoub2011_verify_confounding_output.txt`
- `analysis/StatDesign_app_output_complete_confounding.txt`
- `analysis/StatDesign_app_output_partial_confounding.txt`
- `data/Dabdoub2011_lentil_complete_confounding_7_replicates.csv`
- `data/Dabdoub2011_lentil_partial_confounding_7_replicates.csv`
- `scripts/Dabdoub2011_verify_confounding.R`
- `source_supplement/16_lentil_complete_confounding.csv`
- `source_supplement/16_lentil_partial_confounding.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
