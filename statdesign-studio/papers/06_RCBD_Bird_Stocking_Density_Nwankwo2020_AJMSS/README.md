# 06 RCBD Bird Stocking Density Nwankwo2020 AJMSS

**Paper.** Nwankwo, C. H. and Onah, J. C. (2020). Comparison of Methods of Estimating Missing Values in Randomized Complete Block Designs (RCBD) for Various Number of Missing Values. African Journal of Mathematics and Statistics Studies, 3(1), 54–67. https://abjournals.org/ajmss/3/1/comparison-of-methods-of-estimating-missing-values-in-randomized-complete-block-designs-rcbd-for-various-number-of-missing-values

**Licence.** Not recorded (see the journal page). The PDF is the copy served openly by the journal or the authors' sponsor and is kept unmodified in `paper/`; the data are the published tables, entered by hand.

**Design.** RCBD from an experiment at the Department of Animal Science, University of Nigeria, Nsukka (July 2010): six stocking densities (T1 to T6 = 0.9, 0.41, 0.27, 0.25, 0.21, 0.2 m² per bird) observed at six ages (16 to 21 weeks, the blocks); response = average weight gain; 36 values (Table 1 of the paper). The values are published cell means, one per treatment and age.

## What the paper did
The paper compares ways of handling missing values in an RCBD (do nothing, listwise deletion, overall and group mean imputation, least-squares imputation) by deleting 1, 2 or 3 values from this complete data set and comparing the MSE with the complete-data MSE (0.538). Only the complete-data analysis (Table 9) is replicated here.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
RCBD page. Response = weight gain; Treatment = stocking density; Block = age (check the roles: the app can assign the first two columns in reverse). Stocking density is tested against the error after removing the age blocks (25 df).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (Table 9) | Ours (app / R) | Tally |
|---|---|---|---|
| Stocking density SS, MS | 3.83, 0.765 | 3.826, 0.7651 | Yes |
| Stocking density F, p | 1.423, 0.25 | 1.4229, 0.2504 | Yes |
| Age (blocks) SS, MS | 83.43, 16.685 | 83.427, 16.685 | Yes |
| Age F, p | 31.029, 5.93e-10 | 31.029, 5.93e-10 | Yes |
| Residual SS, MS, df | 13.44, 0.538, 25 | 13.443, 0.5377, 25 | Yes |

Every number of Table 9 is reproduced.

## Insights and possible additions
- The stocking density is **not** significant (p = 0.25), and the paper's own text under Table 9 says so ("we fail to reject the null hypothesis"). The abstract and conclusions, however, state that the stocking density has a significant effect: they contradict the complete-data ANOVA.
- The age blocks carry almost all of the variation (SS 83.4 of 100.7), so blocking on age was necessary.
- The residual check flags non-constant variance (Breusch-Pagan p = 0.024; Levene p = 0.61); the other checks pass.
- The data are cell means, not individual birds, so the analysis describes means of means.

## Files in this folder
- `analysis/Nwankwo2020_bird_stocking_density_RCBD.sdsa`
- `analysis/Nwankwo2020_verify_rcbd_output.txt`
- `analysis/StatDesign_app_output_bird_stocking_density.txt`
- `data/Nwankwo2020_bird_weight_gain_36_means_Table1.csv`
- `scripts/Nwankwo2020_verify_rcbd.R`
- `paper/Nwankwo2020_AJMSS_missing_values_in_RCBD.pdf` (the paper)
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
