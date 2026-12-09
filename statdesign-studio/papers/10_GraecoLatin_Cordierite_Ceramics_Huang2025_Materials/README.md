# 10 GraecoLatin Cordierite Ceramics Huang2025 Materials

**Paper.** Huang, Wei, Wang & Zhang (2025). Materials, 18(24), 5550. https://www.mdpi.com/1996-1944/18/24/5550

**Licence.** CC BY 4.0 (open-access article; its own licence statement is printed in the PDF). The PDF is kept unmodified in `paper/`; the data are the published tables or the authors' supplement as stated below.

**Design.** L16 orthogonal array read as a 4 × 4 Graeco-Latin square: sintering temperature (rows, 800, 900, 1000, 1150 °C), holding time (columns, 1 to 4 h), pore former (Latin letters, 0, 5, 10, 15 %) and sintering aid (Greek letters, 6, 9, 12, 15 %); 16 runs (Table 2) with porosity (%), compressive strength (MPa) and thermal shock cycles.

## What the paper did
Studied how the sintering temperature, holding time, pore former and sintering aid change the porosity and strength of honeycomb cordierite ceramics with an L16 orthogonal array and range analysis.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Graeco-Latin Square page, one analysis for the porosity and one for the compressive strength. The ANOVA is calculated from Table 2; the paper itself uses range analysis.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (catalog) | Ours (app / R) | Tally |
|---|---|---|---|
| Every pair of factors has all 16 ordered level pairs once | Yes | Yes, for all 6 pairs | Yes |
| Porosity: holding time | p ≈ 0.0455 | F = 9.963, p = 0.0455 | Yes |
| Residual df | 3 | 3 | Yes |
| Strength: factor ranking changes | Yes | Temperature F = 368 (p = 0.0002), holding time p = 0.025, pore former p = 0.042, aid p = 0.575 | Yes |

The checks against the paper are limited to what the practice catalog states: the paper PDFs are not part of the pack, so the printed tables of the papers were not consulted, and every comparison below is with the numbers in the catalog.

## Insights and possible additions
- For the porosity only the holding time is significant; for the strength the sintering temperature dominates (F = 368), then holding time and pore former.  Why the ranking changes is an engineering question that the 16 runs cannot answer; they only show that it does.
- With 3 residual df every F test is weak, and the strength has a very small error (MS = 0.014), so even small effects reach significance there.
- The paper itself uses range analysis, which ranks the factors but gives no p-values: the ANOVA here is an additional reading of Table 2.

## Files in this folder
- `paper/Huang2025_Materials_cordierite_ceramics.pdf` (the paper)
- `analysis/Huang2025_porosity_graeco_latin.sdsa`
- `analysis/Huang2025_strength_graeco_latin.sdsa`
- `analysis/Huang2025_verify_graeco_latin_output.txt`
- `analysis/StatDesign_app_output_porosity.txt`
- `analysis/StatDesign_app_output_strength.txt`
- `data/Huang2025_cordierite_16_runs_Table2.csv`
- `scripts/Huang2025_verify_graeco_latin.R`
- `source_supplement/22_cordierite_ceramics.csv`
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
