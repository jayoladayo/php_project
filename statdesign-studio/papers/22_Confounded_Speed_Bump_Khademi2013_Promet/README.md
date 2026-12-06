# 22 Confounded Speed Bump Khademi2013 Promet

**Paper.** Khademi, A., Ghorbani Renani, N., Mofarrahi, M., Rangraz Jeddi, A. and Mohd Yusof, N. (2013). The Best Location for Speed Bump Installation Using Experimental Design Methodology. Promet – Traffic & Transportation, 25(6), 565–574. https://hrcak.srce.hr/file/169384

**Licence.** Not recorded (see the journal page). The PDF is the copy served openly by the journal or the authors' sponsor and is kept unmodified in `paper/`; the data are the published tables, entered by hand.

**Design.** 2^4 factorial in two blocks (Day 1, Day 2) with ABCD confounded with the days: A = passengers (1 or 5), B = car speed (10 or 30 km/h), C = distance from the speed bump to the stop point (10 or 20 m), D = surface inclination (0 or 7 %); response = time to the stop point (s); three repeats of each of the 16 combinations = 48 values (Table 2). The paper also added four centre points whose values are not tabulated.

## What the paper did
Used Design-Expert to fit a model with the four significant terms B, C, D and BC (Table 4) and to find the best speed-bump location from the effect plots.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Confounded 2^k page. Response = time; A to D = the four factors coded −1/+1; Block = day. The app retains every estimable factorial effect (14 effects, ABCD is lost to the days) and uses the pure error of the repeats (32 df).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (Table 4) | Ours (R, reduced model with day, B, C, D, BC) | App (all 14 effects) | Tally |
|---|---|---|---|---|
| SS B (speed) | 114.25 | 114.21 | 114.21 | Yes, to rounding |
| SS C (distance) | 88.25 | 88.24 | 88.24 | Yes |
| SS D (inclination) | 5.53 | 5.54 | 5.54 | Yes |
| SS BC | 14.35 | 14.37 | 14.37 | Yes |
| F of B, C, D, BC | 133.21, 102.90, 6.45, 16.74 | 127.06, 98.17, 6.16, 15.98 | 116.71, 90.17, 5.66, 14.68 | No: the error differs |
| Residual | 0.86 on 45 df | 0.899 on 42 df | 0.979 on 32 df | No |
| Significant terms | B, C, D, BC | B, C, D, BC | B, C, D, BC | Yes |

Verdict: **partly**. The four effect sums of squares agree with Table 4 and the same four effects are significant, but the F ratios differ because the paper's error comes from 52 runs (it includes four centre points that are not in the tables), so the residual and its degrees of freedom are not the same.

## Insights and possible additions
- ABCD is completely confounded with the days (the sign of ABCD is −1 for all 24 values of Day 1 and +1 for all 24 of Day 2), so the day effect is untestable apart from that one contrast; the day block SS is 0.13.
- Speed and distance dominate: the time to the stop point falls as the car speed rises and rises with the distance, and the speed × distance interaction is also significant. The number of passengers and the interactions with it do nothing.
- The residual checks fail (normality, constant variance, independence) in the full model; the two replicate sets of the C = 20 m runs are very variable, so the p values should be read with care.
- The centre-point values would allow a curvature test (Table 4 reports p = 0.44); they are not published, so it is not replicated.

## Files in this folder
- `analysis/Khademi2013_speed_bump_confounded_2to4.sdsa`
- `analysis/Khademi2013_verify_confounded_2k_output.txt`
- `analysis/StatDesign_app_output_speed_bump.txt`
- `data/Khademi2013_speed_bump_48_runs_Table2.csv`
- `scripts/Khademi2013_verify_confounded_2k.R`
- `paper/Khademi2013_Promet_speed_bump_location.pdf` (the paper)
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
