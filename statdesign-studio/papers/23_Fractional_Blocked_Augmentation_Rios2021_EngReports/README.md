# 23 Fractional Blocked Augmentation Rios2021 EngReports

**Paper.** Ríos et al. (2021). Engineering Reports. https://doi.org/10.1002/eng2.12289

**Licence.** CC BY (Creative Commons Attribution) (open-access article; its own licence statement is printed in the PDF). The PDF is kept unmodified in `paper/`; the data are the published tables or the authors' supplement as stated below.

**Design.** A 16-run, six-factor (A to F) resolution IV quarter fraction 2^(6-2) in eight blocks of two runs, followed by 10 added runs (26 runs, Table 4); the response is a published simulation. The CSV also holds three interaction columns (AB, AC, AD) and three noise factors (Z1 to Z3); `Stage` marks the initial or the augmented experiment.

## What the paper did
Showed, with a simulated example, that in a blocked fraction the block generators are confounded with interactions and that adding a few runs makes those interactions estimable apart from the blocks.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Fractional Factorial page, on the 16 initial runs only: Response = the simulated response; Factor A to E = A to E and the sixth factor F as an extra factor. The page has no blocks for fractions, so the block structure and the augmentation are examined in the independent check by the rank of the model matrix, as the catalog asks.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Rank of [1, AB, AC, AD, Z1, Z2, Z3], initial 16 runs | 4 | 4 | Yes |
| Rank with the 10 added runs | 7 | 7 | Yes |
| Resolution IV fraction, 16 distinct settings, 8 blocks of two | Yes | I = ABCE = ABDF = CDEF (resolution IV); 8 blocks, 7 block df; all 15 two-factor interaction columns are in the block space | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- In the initial design the three interaction columns AB, AC and AD are indistinguishable from block differences (all 15 two-factor interaction columns lie in the span of the block dummies), which is why the rank is only 4; the 10 added runs give seven independent columns.
- On the app side the 16 runs give a clean resolution IV analysis of the main effects: A to D are significant, E and F are not; the AB, AC and AD alias sets also appear large, but in the original blocked experiment they are exactly the effects the blocks absorb, so they should not be interpreted without the augmentation.
- Data trap: the response is simulated (published as such), and the block labels must not be used as a proxy for the noise effects Z1 to Z3 in the initial design.
- The augmentation has unequal block sizes (block 4 gets three added runs, block 3 none), so the augmented experiment is not a standard design; it needs a model-matrix analysis like the one in the script rather than a balanced ANOVA table.

## Files in this folder
- `paper/Rios2021_EngReports_blocked_fraction.pdf` (the paper)
- `analysis/Rios2021_initial_16_run_fraction.sdsa`
- `analysis/Rios2021_verify_fraction_rank_output.txt`
- `analysis/StatDesign_app_output_initial_fraction.txt`
- `data/Rios2021_blocked_fraction_26_runs_Table4.csv`
- `scripts/Rios2021_verify_fraction_rank.R`
- `source_supplement/17_blocked_fraction_augmentation.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
