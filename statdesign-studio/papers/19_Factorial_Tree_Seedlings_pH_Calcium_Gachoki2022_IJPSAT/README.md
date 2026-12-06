# 19 Factorial Tree Seedlings pH Calcium Gachoki2022 IJPSAT

**Paper.** Gachoki, P., Macharia, L., Ndung'u, K. J. & Ayubu, S. (2022). Application of the Randomized Complete Block Design to Investigate the Effect of Soil pH and the Amount of Calcium in the Soil on the Rate of Growth of Tree Seedlings. International Journal of Progressive Sciences and Technologies (IJPSAT), 32(1), 411-418.

**Licence.** The paper carries a CC BY mark on its first page; the PDF was supplied by the course group and is kept in `paper/`. The data are Table 1 of the paper, entered by hand.

**Design.** Four soil pH levels (4, 5, 6, 7) × three calcium amounts (10, 20, 30 g per m²), three seedlings in each of the 12 combinations (36 seedlings); response = seedling height (cm) after three weeks. The paper calls it a randomized complete block design (the calcium amounts as "blocks"), but the model it writes and the data are those of a two-factor experiment with three repeats per cell.

## What the paper did
Presented the data (Table 1), the means by pH, by calcium and by cell (Tables 2 to 4), box plots (Figures 1 to 3) and one ANOVA (Table 5) with pH, calcium and pH × calcium, and concluded that all three are significant and that the best growth is at pH 6 with 20 g of calcium.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Factorial page (CRD layout). Response = seedling height; Factor A = soil pH; Factor B = calcium; pH and calcium are categories (4 and 3 levels). One value is corrected, see below. The paper's Table 5 fits pH and calcium as numeric variables with 1 df each, which the app does not do; that table is reproduced in the R check.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_24_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper | Ours (app / R) | Tally |
|---|---|---|---|
| Grand mean | 7.036111 | 7.022222 as printed in Table 1; 7.036111 with 5.4 read as 5.9 | Yes, after one correction |
| Table 5 sums of squares and F (pH, calcium, pH:calcium, residual) | 0.813, 0.120, 1.704, 9.345 on 32 df; F 2.785, 0.412, 5.835 | 0.8134, 0.1204, 1.7041, 9.3452; F 2.785, 0.412, 5.835 (numeric model, corrected value) | Yes, after the correction |
| Table 5 p-value, pH | 0.0049 | 0.105 (also the p of the paper's own F = 2.785 on 1 and 32 df) | No |
| Table 5 p-value, calcium | 0.0254 | 0.525 (also the p of the paper's own F = 0.412) | No |
| Table 5 p-value, pH:calcium | 0.0216 | 0.0216 | Yes |
| Table 2, pH means | 6.834, 7.103, 7.403, 7.238 | 6.500, 7.311, 7.422, 6.911 | No |
| Table 3, calcium means | 7.107, 7.383, 6.965 | 6.958, 7.333, 6.817 | No |
| Table 4, cell means (for example pH 4 / calcium 10) | 6.548 | 5.800 | No |
| Best pH and best calcium | pH 6, 20 g | pH 6 (7.42), 20 g (7.33), best cell pH 6 / 20 g (7.63) | Yes |

**The corrected value.** Table 1 prints 5.4 as the second seedling of the pH 4 / calcium 10 cell. With 5.4 the grand mean is 7.0222; the paper states 7.036111, which is the mean with 5.9 (the difference 0.5/36 is exact), Figure 3 shows that cell with median 5.9, and with 5.9 the whole of Table 5 reproduces. The data file keeps both columns, *as printed* and *used*; the analyses use the corrected one.

## Insights and possible additions
- Table 5 is not an RCBD and not the usual two-way ANOVA: pH (four levels) and calcium (three levels) are fitted as straight-line variables with 1 df each. The p-values the paper prints for them (0.0049 and 0.0254) do not belong to its own F ratios (2.785 and 0.412 on 1 and 32 df give 0.105 and 0.525), so with the paper's own model only the interaction is significant, the opposite of its conclusion.
- With pH and calcium as categories (the app's factorial analysis) all three effects are significant: pH F = 20.96, calcium F = 11.32, interaction F = 8.18 (error 24 df), because the response is not a straight line in either factor (it falls at pH 7 and at 30 g of calcium, and the pH 4 / calcium 10 cell is far below the rest).
- The paper's conclusion about the best conditions (pH 6, 20 g of calcium) is supported by the data of Table 1 even though the means of its Tables 2 to 4 are not (they do not average to the paper's own grand mean: 7.14, 7.15 and 7.00 against 7.04).
- The app's variance check flags non-constant variance on the fitted values (Breusch-Pagan p = 0.0004), as the cell with the low pH and low calcium has the largest spread; Levene (p = 0.88) does not.

## Files in this folder
- `analysis/Gachoki2022_seedling_height_pH_calcium_factorial.sdsa`
- `analysis/Gachoki2022_verify_factorial_output.txt`
- `analysis/StatDesign_app_output_seedling_height.txt`
- `data/Gachoki2022_tree_seedlings_36_heights_Table1.csv`
- `scripts/Gachoki2022_verify_factorial.R`
- `paper/Gachoki2022_IJPSAT_tree_seedlings_pH_calcium.pdf`
- `paper/PAPER_LINK.txt` (the citation)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
