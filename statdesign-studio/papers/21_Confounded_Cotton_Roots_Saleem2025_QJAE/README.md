# 21 Confounded Cotton Roots Saleem2025 QJAE

**Paper.** Saleem, W. W. (2025). Partial vs. Complete Confounding in Factorial Agricultural Designs: A Methodological Study Based on MSE Performance. Al-Qadisiyah Journal for Administrative and Economic Sciences (QJAE), 27(4), 268-274. https://doi.org/10.33916/qjae.2025.04268274

**Licence.** Not recorded (see the journal page). The PDF is the copy the publisher or the authors' sponsor serve openly and is kept unmodified in `paper/`; the data are the published tables, entered by hand.

**Design.** 2^3 factorial in five replicates (the paper's "blocks"): nitrogen level (A), herbicide type (B) and cotton variety (C), two levels each; response = mean number of roots per plant (Nineveh, Iraq); 40 plots. The paper re-analyses these data as if each replicate had been split into incomplete blocks, to compare the mean square error (MSE) under different confounding schemes.

## What the paper did
Table 2 analyses the data as a randomized complete block design (the replicates as blocks). Tables 3 to 5 then confound ABC (and, in comparison, AC, AB, or three effects at a time) with the blocks inside each replicate, and Table 6 does the same with partial confounding; it compares the F ratio of the treatments and the MSE and concludes that confounding ABC (non-significant) costs little while confounding AB (significant) loses information.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Confounded 2^k page. Response = roots per plant; Factor A, B, C = nitrogen, herbicide, variety; Block = replicate and block (ten blocks of four plots: (1), ab, ac, bc and a, b, c, abc in each replicate). ABC is confounded in every replicate, which is Table 3 of the paper (error 24 df). The other schemes (Tables 2, 4, 5, 6) are reproduced in the R check.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper | Ours (app / R) | Tally |
|---|---|---|---|
| Table 1 row sums and total SS | 53, 74, 61, 65, 62, 69, 91, 102; total SS 781.775 | the same | Yes |
| Table 2, RCBD: A, B, C, AB sums of squares and F | 126.025 (9.161), 93.025 (6.762), 46.225 (3.360), 99.225 (7.213) | the same | Yes |
| Table 2: error, treatments | 385.15 on 28 df (MS 13.755); treatments 380.975 (F 3.956) | the same | Yes |
| Table 2: SS of AC, BC, ABC | 99.225, 1.225, 4.225 | 1.225, 4.225, 11.025 (the printed F ratios 0.089, 0.307, 0.801 agree with these) | No: the printed column is shifted |
| Table 3, ABC confounded: every row | blocks 33.375, treatments 369.95 (F 4.078), A 8.336, B 6.153, C 3.057, AB 6.563, AC 0.081, BC 0.279, error 362.8 on 24 df | the same | Yes |
| Table 4: AC and AB confounded | F 4.127 / MSE 15.333; F 3.415 / MSE 13.75 | the same | Yes |
| Table 5: four blocks (A, BC, ABC) | F 5.962, MSE 10.05 | the same | Yes |
| Table 5: four blocks (AB, AC, BC) | F 3.695, MSE 18.2 | F 3.795, MSE 18.2 | MSE yes; F is a digit slip |
| Table 6: partial confounding | (AB, ABC) F 3.787, MSE 13.835; (AC, ABC) F 3.424, MSE 15.441 | not reproducible: the paper does not say which replicates confound which effect; none of the 32 possible allocations gives these values | No |

## Insights and possible additions
- The block (replicate) structure is not important in this experiment (replicates F = 0.28, within-replicate blocks F = 0.44), so confounding costs a little power (MSE 13.76 to 15.12 when ABC is confounded) and gains almost nothing here.
- The conclusion that nitrogen, herbicide and their interaction matter is the same under every scheme that leaves them estimable; the variety does not matter (p = 0.08 in the RCBD, 0.09 with ABC confounded).
- The comparison by MSE and F in Tables 4 to 6 mixes models with different error degrees of freedom (28, 24, 16): a smaller MSE with fewer error df is not directly comparable.
- The paper's blocks (Table 1) are replicates; the 'two blocks in one replicate' schemes are a re-analysis of data that were not run in incomplete blocks, so the comparison is about analysis, not about an experiment actually blocked this way.
- The partial confounding of Table 6 cannot be rebuilt without the allocation of the confounded effects to the replicates; the allocation should be stated next to the table.

## Files in this folder
- `analysis/Saleem2025_cotton_roots_complete_confounding_ABC.sdsa`
- `analysis/Saleem2025_verify_confounding_output.txt`
- `analysis/StatDesign_app_output_complete_confounding_ABC.txt`
- `data/Saleem2025_cotton_roots_40_plots_Table1.csv`
- `scripts/Saleem2025_verify_confounding.R`
- `paper/Saleem2025_QJAE_partial_vs_complete_confounding.pdf`
- `paper/PAPER_LINK.txt` (the citation)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
