# 17 Fractional Sugarcane Manuring Chinloy1953 JAgricSci

**Paper.** Chinloy, Innes & Finney (1953). The Journal of Agricultural Science. https://www.cambridge.org/core/journals/journal-of-agricultural-science/article/abs/an-example-of-fractional-replication-in-an-experiment-on-sugar-cane-manuring/8740BA96CAA75DD5965C0609829C2742

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** One-third fraction of a 3^5 design (five three-level factors N, P, K, B, M; 81 of the 243 treatments) in 9 blocks of 9 plots; response = plot yield (agridat `chinloy.fractionalfactorial`).

## What the paper did
Gave an example of fractional replication in a sugar-cane manuring experiment: a one-third fraction of five three-level factors, blocked so that the main effects and the nitrogen interactions could be estimated.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Factorial page (CRD), as a simplification: Factor A, B, C = nitrogen, phosphate, potash; the 81 plots hold every N × P × K combination exactly three times, so the 3 × 3 × 3 factorial with 3 replicates is balanced. The blocks and the factors B and M are not in this model, because the pages do not fit a fraction of three-level factors. The paper's Table 6 model (blocks, five main effects and the four N × other interactions) is fitted in the independent check.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Plots, blocks | 81 plots, blocks 9 | 81 plots in 9 blocks | Yes |
| One-third fraction of 3^5 | Yes | 81 distinct treatments out of 243 | Yes |
| Table 6 model terms (blocks, 5 mains, 4 N × interactions) | Table 6 values not in the pack | Fitted: rank 35, 46 residual df (script) | Not compared |
| Saturated model | Compare the estimable terms | Rank 81 of 81 plots: nothing left for error | Done (script) |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- In the N × P × K analysis only phosphate is significant (F = 6.45, p = 0.003); nitrogen is borderline (p = 0.097). In the Table 6 model, which removes the block, B and M variation from the error, nitrogen (p = 0.010), phosphate, B, M and the N × P interaction (p = 0.034) are all significant: the choice of error changes the conclusions.
- The fraction is balanced for N × P × K, but with 9 blocks of 9 plots some effects are necessarily confounded with blocks; the app's factorial page cannot handle that, so this paper is an extension of the three-level fractionation rather than a replication.
- Treat 0, 1, 2 as categorical levels, as the catalog says; the labelled CSV keeps the five factors in separate columns.

## Files in this folder
- `analysis/Chinloy1953_sugar_cane_N_P_K_factorial.sdsa`
- `analysis/Chinloy1953_verify_fraction_output.txt`
- `analysis/StatDesign_app_output_sugar_cane_NPK.txt`
- `data/Chinloy1953_sugar_cane_81_plots_one_third_fraction.csv`
- `scripts/Chinloy1953_verify_fraction.R`
- `source_supplement/chinloy.fractionalfactorial.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
