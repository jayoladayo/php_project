# 19 Fractional CNC Spinning Thinning AbdAlrazzaq2018 JMMP

**Paper.** Abd-Alrazzaq, Ahmed & Younes (2018). Journal of Manufacturing and Materials Processing, 2(3), 59. https://www.mdpi.com/2504-4494/2/3/59

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** 2^(6-2) resolution IV fraction, 16 distinct settings observed twice (32 runs, Appendix A, Table A1): feed A, mandrel speed B, sheet thickness C, passes D, spinning ratio E, lubrication F (without, with). Four numeric responses are in the CSV; the analysis here is for the maximum thinning (%).

## What the paper did
Screened six process factors of CNC sheet spinning with a fractional factorial and measured the thinning, springback, roughness and out-of-roundness of aluminum cups.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Fractional Factorial page. Response = maximum thinning (%); Factor A to E = feed, mandrel speed, sheet thickness, passes, spinning ratio; lubrication is the extra factor F. The repeated settings give the pure error (16 df).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_29_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Generator ABCE | +1 | +1 | Yes |
| Generator ADEF (lubrication without = −1, with = +1) | −1 | +1 (it is −1 only if lubrication is coded without = +1) | No (sign) |
| Generator BCDF (same coding) | −1 | +1 (−1 only with the reversed lubrication coding) | No (sign) |
| Distinct settings and repeats | 16 settings, each twice | 16 settings, 32 runs | Yes |
| Pure-error SS, maximum thinning | 109.02395 on 16 df | 109.02395 on 16 df | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- Only the sign of two generators differs, and only for the stated coding: with lubrication coded without = +1 the catalog's signs are obtained, so the catalog's coding note is probably the other way round. The sign does not change any F test, only which half of the 2^6 was run.
- The repeats give a true pure error (16 df), so the 15 estimable alias sets can all be tested; with an unreplicated fraction the same table would need pooling.
- The app's variance checks react to settings whose two repeats are almost identical (a huge Levene F where there is almost no spread inside a setting), so read that flag with care.

## Files in this folder
- `analysis/AbdAlrazzaq2018_max_thinning_fraction.sdsa`
- `analysis/AbdAlrazzaq2018_verify_fraction_output.txt`
- `analysis/StatDesign_app_output_max_thinning.txt`
- `data/AbdAlrazzaq2018_CNC_spinning_32_runs_TableA1.csv`
- `scripts/AbdAlrazzaq2018_verify_fraction.R`
- `source_supplement/19_cnc_spinning_screening.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
