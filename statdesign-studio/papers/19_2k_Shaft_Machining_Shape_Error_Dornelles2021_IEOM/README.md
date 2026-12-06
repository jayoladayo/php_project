# 19 2k Shaft Machining Shape Error Dornelles2021 IEOM

**Paper.** Dornelles, J. A., Rodrigues da Silva, J. & Visintainer Lerman, L. (2021). Optimization of the Shaft Machining Process Using 2k Factorial Design. Proceedings of the International Conference on Industrial Engineering and Operations Management, Sao Paulo, Brazil, April 5-8, 2021 (IEOM Society International).

**Licence.** Not recorded (see the journal page). The PDF is the copy the publisher or the authors' sponsor serve openly and is kept unmodified in `paper/`; the data are the published tables, entered by hand.

**Design.** Replicated 2^3 factorial in two blocks: feed rate (10, 30 mm/min), depth of cut (30, 50 µm) and tool tip radius (1, 3 mm); the eight combinations were turned twice on a CNC lathe, one replicate per day (block), 16 steel shafts; response = shaft shape error (µm), measured with a micrometer.

## What the paper did
Planned the experiment in Minitab, randomized the run order within each day, and analysed the shape error with the ANOVA of Table 3: feed rate, depth of cut and the feed × depth and feed × radius interactions are significant.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
2^k Factorial page. Response = shaft shape error; Factor A, B, C = feed rate, depth of cut, tool tip radius; Block = day. The block effect is taken out and the error has 7 df.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (Table 3) | Ours (app / R) | Tally |
|---|---|---|---|
| Blocks | SS 7.563, F 27.320, p 0.001 | 7.5625, 27.32, 0.0012 | Yes |
| Feed rate | SS 10.563, F 38.160, p 0.000 | 10.5625, 38.16, 0.0005 | Yes |
| Depth of cut | SS 105.063, F 379.580, p 0.000 | 105.0625, 379.58, < 0.0001 | Yes |
| Radius | SS 0.562, F 2.030, p 0.197 | 0.5625, 2.03, 0.197 | Yes |
| Feed × depth | SS 7.562, F 27.320, p 0.001 | 7.5625, 27.32, 0.0012 | Yes |
| Feed × radius | SS 3.063, F 11.060, p 0.013 | 3.0625, 11.06, 0.0127 | Yes |
| Depth × radius | SS 0.063, F 0.230, p 0.649 | 0.0625, 0.23, 0.649 | Yes |
| Feed × depth × radius | SS 0.563, F 2.030, p 0.197 | 0.5625, 2.03, 0.197 | Yes |
| Error and total | 1.938 on 7 df (MS 0.277); total 136.938 on 15 df | 1.9375 on 7 df (MS 0.2768); total 136.9375 | Yes |

Every number of Table 3 reproduces from the 16 values of Table 2 (the paper prints them with a decimal comma and rounds to three decimals).

## Insights and possible additions
- Depth of cut dominates (SS 105 of 137, 77 %): raising it from 30 to 50 µm increases the mean shape error from 17.5 to 22.6 µm.
- The feed × depth interaction is real: a higher feed rate raises the error by 3 µm at 30 µm depth of cut but by only 0.25 µm at 50 µm, so the best setting is low feed and shallow cut (mean 16 µm).
- The two days differ (block SS 7.56, F = 27), so blocking by day was worth it; the radius has no effect (p = 0.197) and can be set freely.
- The "Standard order" column of Table 2 does not match the factor settings (for example standard order 6 appears with the low settings); the response is paired with the printed settings, which reproduce Table 3.

## Files in this folder
- `analysis/Dornelles2021_shaft_shape_error_2cubed_blocks.sdsa`
- `analysis/Dornelles2021_verify_2k_output.txt`
- `analysis/StatDesign_app_output_shaft_shape_error.txt`
- `data/Dornelles2021_shaft_shape_error_16_shafts_Table2.csv`
- `scripts/Dornelles2021_verify_2k.R`
- `paper/Dornelles2021_IEOM_shaft_machining_2k.pdf`
- `paper/PAPER_LINK.txt` (the citation)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
