# 24 SplitPlot Oats Yates1935 JRSSsupp

**Paper.** Yates, F. (1935). Complex Experiments. Supplement to the Journal of the Royal Statistical Society, 2(2), 181–247. https://academic.oup.com/jrsssb/article/2/2/181/7026418

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** Split-plot at Rothamsted: 6 blocks, each with three whole plots (the varieties Golden Rain, Marvellous, Victory) split into 4 subplots (nitrogen 0, 0.2, 0.4, 0.6 cwt per acre); 72 subplots (agridat `yates.oats`); response = yield in quarter-pounds per subplot (the `grain` column holds pounds per subplot).

## What the paper did
Used the oats experiment to explain how complex experiments, in particular split-plot designs, are laid out and analysed with separate whole-plot and subplot errors.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Split-Plot page. Response = yield; Factor A = variety (the whole-plot factor); Factor B = nitrogen (subplot); Block = block. Variety is tested against the block × variety error (10 df); nitrogen and the interaction against the subplot error (45 df).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_24_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Whole-plot error df | 10 | 10 | Yes |
| Subplot error df | 45 | 45 | Yes |
| Variety (whole plots) | (no printed values in the catalog) | F = 1.485, p = 0.272 | Yes |
| Nitrogen and interaction (subplots) | (no printed values in the catalog) | F = 37.69, p < 0.0001; interaction F = 0.303, p = 0.932 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- Two error terms matter: the variety is judged against the whole-plot error (MS = 601, 10 df) and the nitrogen against the much smaller subplot error (MS = 177, 45 df); using one pooled error would overstate the evidence about the variety.
- Nitrogen raises the yield in the same way in all three varieties (interaction p = 0.93), so the nitrogen recommendation does not depend on the variety.
- The quarter-pound unit is the unit of Yates: the `grain` column in pounds is the same yield divided by four.

## Files in this folder
- `analysis/StatDesign_app_output_oats.txt`
- `analysis/Yates1935_oats_split_plot.sdsa`
- `analysis/Yates1935_verify_split_plot_output.txt`
- `data/Yates1935_oats_72_subplots_split_plot.csv`
- `scripts/Yates1935_verify_split_plot.R`
- `source_supplement/yates.oats.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
