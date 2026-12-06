# 18 2k Maintenance Internet Sustainability Karevan2018 JMPM

**Paper.** Karevan, A. (2018). Analyze the Effect of the Maintenance Activities on the Internet Sustainability by Using 2k Factorial Experiment Design. Journal of Modern Processes in Manufacturing and Production, 7(2), 5-16.

**Licence.** Not recorded (see the journal page). The PDF is the copy the publisher or the authors' sponsor serve openly and is kept unmodified in `paper/`; the data are the published tables, entered by hand.

**Design.** Replicated 2^3 factorial at an Iranian internet service provider (Saba net): bulkhead model (A), splitter model (B) and snipping method (C), two levels each; four experts each reported the number of maintenance activities of the last two months at every setting (4 repeats, 32 counts).

## What the paper did
Ran a 2^3 factorial analysis of the counts (Tables 2 and 3, Figures 1 to 7) and concluded that the splitter (B), the snipping method (C) and their interaction (BC) affect the sustainability, while the bulkhead (A) does not.

## How it was replicated in StatDesign Studio (https://boxwish.shinyapps.io/statdesign-studio/)
2^k Factorial page. Response = number of maintenance activities; Factor A, B, C = bulkhead, splitter, snipping method. The four experts are the repeats, giving 24 df of error.

Each analysis was saved with *Share analysis* (`analysis/*.sdsa`). To reopen one, drag the `.sdsa` file onto the app (or use Open analysis). The project file `StatDesign_26_papers_all_datasets.sdproj` in the pack root reloads every dataset.

## Do the values tally?
| Quantity | Paper | Ours (app / R) | Tally |
|---|---|---|---|
| Cell sums, Table 2 (1, a, b, ab, c, ac, bc, abc) | 66, 62, 39, 36, 32, 27, 13, 12 | 66, 62, 39, 36, 32, 27, 13, 12 | Yes |
| Sums of squares, Table 3 (A, B, C, AB, AC, BC, ABC) | 5.28125, 236.5312, 442.5312, 0.78125, 0.03125, 11.28125, 0.28125 | the same | Yes |
| Error and total, Table 3 | 50.25 on 24 df; total 746.9687 | 50.25 on 24 df; total 746.9688 | Yes (rounding) |
| F ratios, Table 3 | 2.5223, 112.97, 211.35, 0.3731, 0.0149, 5.3880, 0.1343 | 2.5224, 112.97, 211.36, 0.3731, 0.0149, 5.3881, 0.1343 | Yes (rounding) |
| Decision at F(0.05; 1, 24) = 4.26 | B, C and BC significant | B, C and BC significant (p = 0.029 for BC) | Yes |
| Means plotted in Figures 2 to 7 | for example A: 8.5 and 7.5; B: about 10.25 and 5.75; C: about 11.75 and 4.25 | from Table 1: A 9.375 and 8.5625; B 11.69 and 6.25; C 12.69 and 5.25 | No |

The tables of the paper reproduce exactly from its own Table 1. The plotted means of Figures 2 to 7 do not: they were read from the plots (about ± 0.25) and are about 1 count below the Table 1 means (grand mean 8.0 in the plots against 8.97 in the data), and the B and C differences in the plots (4.5 and 7.5) are smaller than those of Table 3 (5.44 and 7.44 from the same data give SS 236.53 and 442.53). The plots appear to come from a different version of the data. The printed total 746.9687 is 746.96875 rounded down.

## Insights and possible additions
- Only the splitter, the snipping method and their interaction matter (F = 113, 211 and 5.4). The interaction is modest: switching to snipping method 2 cuts the count by about 8.6 with splitter 1 and about 6.3 with splitter 2.
- The paper's conclusion that the bulkhead does not matter is supported (p = 0.125).
- The four experts are treated as repeats; they are four different people reporting counts, so the error mixes expert-to-expert and random variation. The counts are small integers; the residuals pass the normality and equal-variance checks, and the app's independence check flags the row order, which is only the order of the experts within each cell.
- The paper's text about "interaction diagrams" and the reference to the F value (4.26) are correct; its Figure 1 chart and Figures 2 to 7 should be redrawn from Table 1.

## Files in this folder
- `analysis/Karevan2018_maintenance_activities_2cubed.sdsa`
- `analysis/Karevan2018_verify_2k_output.txt`
- `analysis/StatDesign_app_output_maintenance_activities.txt`
- `data/Karevan2018_maintenance_activities_32_counts_Table1.csv`
- `scripts/Karevan2018_verify_2k.R`
- `paper/Karevan2018_JMPM_maintenance_internet_sustainability_2k.pdf`
- `paper/PAPER_LINK.txt` (the citation)

`scripts/` recomputes the analysis independently in base R (no packages); run it from inside `scripts/` with `Rscript`. Its printed output is saved in `analysis/*_output.txt`; the app's own ANOVA and assumption-check text is in `analysis/StatDesign_app_output_*.txt`.
