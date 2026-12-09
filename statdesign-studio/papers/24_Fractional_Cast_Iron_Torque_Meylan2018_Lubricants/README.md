# 24 Fractional Cast Iron Torque Meylan2018 Lubricants

**Paper.** Meylan, Saeidi & Wasmer (2018). Lubricants. https://www.mdpi.com/2075-4442/6/1/2

**Licence.** CC BY 4.0 (open-access article; its own licence statement is printed in the PDF). The PDF is kept unmodified in `paper/`; the data are the published tables or the authors' supplement as stated below.

**Design.** 2^(4-1) half fraction, I = ABCD (resolution IV), 8 texture runs (Table 2): feature depth A (10, 50 µm), feature diameter B (100, 300 µm), area fraction C (5, 10 %), sliding direction D (15°, 90°); response = run-level average maximum torque (N·m). The seven untextured reference samples are outside the fraction.

## What the paper did
Used a fractional factorial plan of eight textured surfaces to study how texture geometry and sliding direction change the friction torque, and fitted a reduced model.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Fractional Factorial page. Response = average maximum torque; Factor A to D = depth, diameter, area fraction, direction. In step 4 the contrasts D, AC and AD are put into the error (3 df), giving the paper's reduced model A, B, C and AB (= CD).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Defining relation | I = ABCD (resolution IV) | ABCD = +1 for all 8 runs | Yes |
| Alias AB = CD | Yes | The AB and CD columns are identical | Yes |
| F for AB (= CD) in the model A + B + C + AB | F(1, 3) = 16.96 | F(1, 3) = 16.963 | Yes |
| p for AB (= CD) | 0.0259 | 0.02594 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- The significant effect is AB, but AB is aliased with CD (area fraction × direction): the fraction cannot say which of the two interactions acts, only the physical reasoning can.
- The three residual df exist only because the contrasts D, AC and AD are assumed to be noise; with just 8 runs this is an assumption about effect sparsity, not a pure error.
- The app's variance check flags non-constant variance for this model (Breusch-Pagan p = 0.019), which is unsurprising with 8 runs and a pooled error.

## Files in this folder
- `paper/Meylan2018_Lubricants_textured_cast_iron.pdf` (the paper)
- `analysis/Meylan2018_torque_fraction.sdsa`
- `analysis/Meylan2018_verify_fraction_output.txt`
- `analysis/StatDesign_app_output_torque.txt`
- `data/Meylan2018_textured_cast_iron_torque_8_runs_Table2.csv`
- `scripts/Meylan2018_verify_fraction.R`
- `source_supplement/18_cast_iron_torque.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
