# 18 GraecoLatin Alumina Film Loss Shuyi2002 Benelux

**Paper.** Shuyi et al. (2002). IEEE/LEOS Benelux Chapter Symposium. https://photonics-benelux.org/wp-content/uploads/pb-files/proceedings/2002/s02p67.pdf#page=3

**Licence.** Not recorded in the practice catalog (see the journal page). No PDF is included here; the Paper link opens the paper. The data are the published tables or the agridat plot-level files named in the catalog.

**Design.** L16 orthogonal array read as a 4 × 4 Graeco-Latin square: argon flow (rows), oxygen flow (columns), sputtering power (Latin letters) and substrate temperature (Greek letters), each at four levels L1 to L4; 16 measured optical losses (dB/cm), Table 2; `Run order` is kept as metadata.

## What the paper did
Optimised the sputtering conditions of aluminum oxide films for low optical loss with an orthogonal array and analysed the four factors by ANOVA (Tables 2 and 3).

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Graeco-Latin Square page. Response = optical loss; Row = argon, Column = oxygen, Treatment = power, Greek letter = temperature. The levels are the printed design matrix; one row's printed physical settings look inconsistent with its code and the stated levels.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_25_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Every pair of factors has all 16 ordered level pairs once | Yes | Yes, for all 6 pairs | Yes |
| Residual df | 3 | 3 | Yes |
| p-values of the four effects | All above 0.05 | argon 0.651, oxygen 0.903, power 0.286, temperature 0.280 | Yes |
| Total sum of squares | 68.666 (Table 3) | 20.3346 (recomputed from the printed responses) | No |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- The significance decisions of the paper are reproduced, but the printed total sum of squares (68.666) cannot be obtained from the printed responses (20.3346): either some responses or the table are mistyped, or the table is for another scale. Students can use this to practise checking a published ANOVA table.
- With 3 residual df and a Shapiro-Wilk p of 0.017 for the residuals, the app flags non-normality: with 16 runs and 12 df used by the factors, the F tests have little power and should not be over-read.
- Power (p = 0.286) and temperature (p = 0.280) carry the largest sums of squares, but nothing is significant at the 5 % level.

## Files in this folder
- `analysis/Shuyi2002_optical_loss_graeco_latin.sdsa`
- `analysis/Shuyi2002_verify_graeco_latin_output.txt`
- `analysis/StatDesign_app_output_optical_loss.txt`
- `data/Shuyi2002_optical_loss_16_runs_Table2.csv`
- `scripts/Shuyi2002_verify_graeco_latin.R`
- `source_supplement/21_optical_film_loss.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
