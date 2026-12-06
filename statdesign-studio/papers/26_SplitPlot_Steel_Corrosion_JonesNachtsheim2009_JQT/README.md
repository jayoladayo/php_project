# 26 SplitPlot Steel Corrosion JonesNachtsheim2009 JQT

**Paper.** Jones, B. and Nachtsheim, C. J. (2009). Split-Plot Designs: What, Why, and How. Journal of Quality Technology, 41(4), 340–361. https://doi.org/10.1080/00224065.2009.11917790 (open PDF: https://www.jmp.com/content/dam/jmp/documents/en/white-papers/split-plot-designs-what-why-and-how.pdf)

**Licence.** Not recorded (see the journal page). The PDF is the copy served openly by the journal or the authors' sponsor and is kept unmodified in `paper/`; the data are the published tables, entered by hand.

**Design.** Split-plot corrosion experiment of Box, Hunter and Hunter, as presented in the paper (Table 1): four steel bars, each with a different coating (C1 to C4), are heated together in a furnace run whose temperature (360, 370 or 380 °C) is set once per run; six runs, two per temperature, 24 bars; response = corrosion resistance. The runs are the whole plots, the coatings the subplots.

## What the paper did
Used the experiment to show why a split-plot structure needs two error terms, and analysed it with the ANOVA of Table 11 (whole-plot error MS 4813.2, split-plot error MS 124.5).

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
Split-Plot page. Response = corrosion resistance; Factor A (whole-plot treatment) = temperature; Factor B (subplot treatment) = coating; the furnace run is the whole-plot identifier. Temperature is tested against the whole-plot error (3 df); coating and temperature × coating against the subplot error (9 df).

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper (Table 11 and text) | Ours (app / R) | Tally |
|---|---|---|---|
| Whole-plot error MS (3 df) | 4813.2 | 4813.21 | Yes |
| Subplot error MS (9 df) | 124.5 | 124.54 | Yes |
| Total SS | 49638.6 | 49638.62 | Yes |
| Temperature F, p | 2.75, 0.209 | 2.7548, 0.2093 | Yes |
| Coating F, p | 11.48, 0.002 | 11.480, 0.0020 | Yes |
| Temperature × coating F, p | 4.38, 0.024 | 4.3757, 0.0241 | Yes |

Every printed number is reproduced.

## Insights and possible additions
- Temperature is judged against the large whole-plot error (MS 4813 on 3 df) and is not significant (p = 0.21), while coating and the interaction are tested against the much smaller subplot error (MS 125 on 9 df) and are significant. A completely randomized analysis with one pooled error would reverse the conclusion about the temperature.
- The whole-plot variance component is about (4813.2 − 124.5)/4 = 1172, many times the subplot variance: furnace runs differ far more than bars inside a run.
- The independence check flags the run structure (Breusch-Godfrey on the whole-plot residuals p = 0.016); with only six whole plots it has little power, and the split-plot model is what accounts for it.
- Run 3 (380 °C) gives very high resistances (127 to 212): a large run effect, and the reason the temperature test is weak.

## Files in this folder
- `analysis/JonesNachtsheim2009_steel_corrosion_split_plot.sdsa`
- `analysis/JonesNachtsheim2009_verify_split_plot_output.txt`
- `analysis/StatDesign_app_output_steel_corrosion.txt`
- `data/JonesNachtsheim2009_steel_corrosion_24_bars_Table1.csv`
- `scripts/JonesNachtsheim2009_verify_split_plot.R`
- `paper/JonesNachtsheim2009_JQT_split_plot_designs.pdf` (the paper)
- `paper/PAPER_LINK.txt` (the link to the paper)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
