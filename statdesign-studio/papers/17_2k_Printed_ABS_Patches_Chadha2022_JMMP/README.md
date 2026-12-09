# 17 2k Printed ABS Patches Chadha2022 JMMP

**Paper.** Chadha, James, Jasiuk & Patterson (2022). Journal of Manufacturing and Materials Processing, 6(5), 103. https://www.mdpi.com/2504-4494/6/5/103

**Licence.** CC BY 4.0 (open-access article; its own licence statement is printed in the PDF). The PDF is kept unmodified in `paper/`; the data are the published tables or the authors' supplement as stated below.

**Design.** Replicated 2^3 factorial: print speed (10, 50 mm/s), raster angle (0/90°, 45/135°), deposition temperature (220, 240 °C); two specimens at each of the eight settings (16 specimens, Tables 2 and 3); responses = force at failure (N) and maximum displacement (mm). The published control means are outside the factorial.

## What the paper did
Printed patches on cracked ABS bars, tested them to failure, and analysed the effect of the printing parameters with a full factorial (Table 4 uses a Box-Cox transformed response).

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
2^k Factorial page. Response = force at failure; Factor A, B, C = print speed, raster angle, deposition temperature. The repeats give 8 df of pure error.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Mean force at 10 mm/s | 2122.50 N | 2122.50 N | Yes |
| Mean force at 50 mm/s | 1843.25 N | 1843.25 N | Yes |
| Pure error, force at failure | 21,382 N² on 8 df | 21,382 N² on 8 df | Yes |
| Table 4 p-values (Box-Cox scale) | No values in the catalog | Raw-scale ANOVA given; not compared | Not compared |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- On the raw scale the speed × temperature interaction (F = 95.2) is large: raising the print speed from 10 to 50 mm/s lowers the mean force by about 530 N at 220 °C but by only about 30 N at 240 °C, so the two main effects cannot be read separately.
- Raster angle and the other interactions are not significant; only three of the seven effects matter.
- The paper's Box-Cox transformation changes the p-values: the transform and its parameter are in the paper and are not part of this raw-scale replication.

## Files in this folder
- `paper/Chadha2022_JMMP_printed_ABS.pdf` (the paper)
- `analysis/Chadha2022_force_at_failure_2cubed.sdsa`
- `analysis/Chadha2022_verify_2k_output.txt`
- `analysis/StatDesign_app_output_force_at_failure.txt`
- `data/Chadha2022_printed_ABS_patches_16_specimens_Tables2_3.csv`
- `scripts/Chadha2022_verify_2k.R`
- `source_supplement/28_printed_abs_patches.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
