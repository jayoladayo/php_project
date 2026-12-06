# StatDesign Studio – replication of twenty-four published experimental-design papers

KFUPM Experimental Design, Group 4. App: https://boxwish.shinyapps.io/statdesign-studio/ (papers 01 to 07 run 15 November 2026; papers 08 to 12 added 22 November 2026 from the group's confirmation results; papers 13 to 22 added 6 December 2026 from the practice catalog; papers 23 and 24 added 6 December 2026 from PDFs supplied by the group).

Each numbered folder holds one paper and has the same layout:

| Sub-folder | Contents |
|---|---|
| `paper/` | The open-access PDF, or a link file for the two large PDFs (03, 07) |
| `data/` | Labelled CSV(s) used in the app (full column names with units); `source_supplement/` keeps the authors' original file where there was one |
| `analysis/` | StatDesign Studio saved analyses (`.sdsa`), the app's ANOVA + assumption-check text, and the Python verification output |
| `scripts/` | Independent Python re-computation (`*_verify_*.py` + shared `doe_anova.py`) |
| `README.md` | Citation, licence, what the paper did, app settings, tally table, insights and additions |

`StatDesign_24_papers_all_datasets.sdproj` (this folder) reloads all twenty-six datasets into the app via *Open project*.

## Summary

| # | Design | Paper | App module | Do the values tally? | Main finding |
|---|---|---|---|---|---|
| 01 | RCBD | Tessema et al. 2022, PeerJ – potato varieties | RCBD | Yes, exactly (MS, σ²g, GCV, H²) | Total-yield row of the combined ANOVA does not match the supplement |
| 02 | RCBD | Maulana et al. 2020, Data in Brief – sweet potato genotypes | RCBD | Means yes; ANOVA only on √yield | Undisclosed √ transform; check-variety data stored as exact square roots |
| 03 | Graeco-Latin square | Łaźniewska-Piekarczyk et al. 2026, Materials – SCC air voids | Graeco-Latin Square | Yes, all six ANOVAs exactly | Only w/b significant (air loss, micropores) |
| 04 | Factorial (3×4×4 in RCBD) | Carlos et al. 2026, PLOS ONE – cowpea Zn × Fe | Factorial | Yes, exactly | CV 0.23 % is implausible for field data; variance and independence checks fail |
| 05 | Factorial (4×4 in RCBD, 3 sites) | Yeshiwas et al. 2024, PLOS ONE – onion variety × N | Factorial (row/column) | Yes (means, CV 20.77 %, LSD 2.25) | Pooled model hides significant location × variety and location × N |
| 06 | 2^k (two 2³) | Pellei et al. 2026, Micromachines – CO₂ laser kerf | 2^k Factorial | Yes (SS and % contributions) | Interactions negligible on log scale; table copy errors |
| 07 | 2^k (2⁴, 2 replicates) | Pan & Lei 2025, Materials – Al₂O₃ ALD | 2^k Factorial | Yes (to rounding) | Lack of fit F = 82: against pure error every effect is significant |
| 08 | One sample | Uddin et al. 2023, Heliyon – groundwater pH | One sample | Yes, exactly (t = −9.52, df = 17) | Mean pH 7.67 is significantly below the 8.5 limit |
| 09 | CRD | Chacrabati et al. 2013, Bangladesh J. Animal Science – broiler diets | CRD | Yes: everything printed agrees (means, SE, **); no F printed | Only plantain 0.5 % differs (data rebuilt from means and SEs) |
| 10 | RCBD | Yadeta 2024, J. Scientific Agriculture – vetch and oats | RCBD | Yes: means, CV 18.68 % and P agree; no F printed | Bonsa oats and the Bonsa + vetch mixture yield most; block structure assumed (data rebuilt) |
| 11 | Latin square | Bacharach, Chance & Middleton 1940, Biochemical Journal – diffusing factor | Latin Square | Yes, all three F ratios (0.172, 1.168, 3.910) | Order of injection has no effect; rabbits differ |
| 12 | Factorial (3×3×3 CRD) | Chan & Asrah 2026, EKST – fruit shelf life | Factorial | Yes (total SS 2522.1, whole ANOVA table) | Preservative and storage dominate; two interactions |
| 13 | Confounded 2³ (two layouts) | Dabdoub 2011, Iraqi J. Statistical Sciences – lentil dry weight | Confounded 2^k | Yes (confounding pattern, 6 of 7 and 7 of 7 contrasts) | ABC is lost under complete confounding and recovered under partial confounding |
| 14 | Fractional 2^(6-2) in blocks | Ríos et al. 2021, Engineering Reports – adding runs to a blocked fraction | Fractional Factorial | Yes (rank 4 → 7) | The block generators hide the interactions until runs are added |
| 15 | Fractional 2^(4-1) | Meylan et al. 2018, Lubricants – torque on textured cast iron | Fractional Factorial | Yes (I = ABCD, F = 16.96, p = 0.0259) | Only AB (= CD) is significant, and the alias cannot be resolved |
| 16 | Graeco-Latin 4×4 | Huang et al. 2025, Materials – cordierite ceramics | Graeco-Latin Square | Yes (holding time p = 0.0455 for the porosity) | The ranking of the factors changes between porosity and strength |
| 17 | Latin square 5×5 | Cochran 1940, Annals of Mathematical Statistics – wireworms | Latin Square | Yes (12 residual df) | The decision changes from raw counts (p = 0.068) to sqrt(count + 1) (p = 0.020) |
| 18 | RCBD | Ryder 1981, Experimental Agriculture – groundnut | RCBD | Yes (block-3 residuals −1.12 and +1.30) | Swapping two plot labels moves p from 0.059 to 0.0001 |
| 19 | Factorial 4 × 3 (3 seedlings per cell) | Gachoki et al. 2022, IJPSAT – tree seedlings, soil pH and calcium | Factorial | Partly: Table 5 reproduces after one Table 1 value is corrected (5.4 to 5.9); its p-values for pH and calcium are wrong and Tables 2 to 4 do not match Table 1 | With the paper's own F ratios only the interaction is significant; with categories all three are |
| 20 | 2^k (2³, 2 replicates) | Chadha et al. 2022, JMMP – printed ABS patches | 2^k Factorial | Yes (means and pure error; Table 4 is Box-Cox and has no catalog values) | Speed, temperature and speed × temperature are significant |
| 21 | Factorial 5×4 in RCBD | Piepho & Edmondson 2018, J. Agronomy and Crop Science – turnip | Factorial | Yes (df 4, 3, 12, 38) | Density, spacing and the interaction are significant |
| 22 | Split-plot | Yates 1935, JRSS Supplement – oats | Split-Plot | Yes (error df 10 and 45) | Nitrogen matters; variety and the interaction do not |
| 23 | 2^k (2³, 4 repeats) | Karevan 2018, J. Modern Processes in Manufacturing and Production – internet maintenance | 2^k Factorial | Tables 2 and 3 yes (exact); the means plotted in Figures 2 to 7 no | Splitter, snipping method and their interaction matter; the figures do not match Table 1 |
| 24 | 2^k (2³ in two blocks) | Dornelles et al. 2021, IEOM Conference – CNC shaft machining | 2^k Factorial | Yes, every number of Table 3 (blocks, effects, error 1.938 on 7 df) | Depth of cut and feed rate matter, with feed × depth and feed × radius interactions |

## Notes
- The mix of papers 01 to 07 is RCBD 2, Graeco-Latin 1, factorial 2, 2^k 2. Papers 08 to 12 add one sample 1, CRD 1, RCBD 1, Latin square 1 and factorial 1.
- Papers 09 and 10 publish only summary statistics (means and SEs, treatment means and CV), so their data are **reconstructions** that reproduce those statistics exactly; only the F test and the means are checked, not the authors' raw data. Papers 08, 11 and 12 use the authors' own raw data.
- Papers 08 to 18 and 20 to 22 carry no PDF (the DOI or paper link opens the paper); their licences were not recorded. Papers 19, 23 and 24 keep the PDF the group supplied (paper 19 carries a CC BY mark; the other two have no recorded licence). The checks of papers 08 to 24 are base-R scripts (`Rscript`), not Python.
- Papers 13 to 18 and 20 to 22 come from the practice catalog (`DOE_Practice_Catalog`) and its pack. The paper PDFs were not available, so the tally of these papers is against the numbers the catalog states, not against the printed tables; where the catalog gives no number the table says *Not compared*.
- Paper 19 replaced the wheat serpentine RCBD (Gilmour et al. 1997), whose file had 107 varieties against the catalog's 108 and whose paper was not available to check. It was checked against its printed tables: Table 5 reproduces after correcting one value of Table 1 (5.4 to 5.9), but its p-values for pH and calcium do not follow from its own F ratios.
- Papers 19, 23 and 24 were checked against the printed tables: paper 24 reproduces every number of its Table 3; paper 23 reproduces Tables 2 and 3 but the means plotted in its Figures 2 to 7 do not match its Table 1.
- The mix of papers 13 to 22: confounded 1, fractional 2, Graeco-Latin 1, Latin square 1, RCBD 1, 2^k 1, factorial 2 and split-plot 1. Papers 23 and 24 are both 2^3 factorials (paper 24 in two blocks).
- All papers with a PDF in their folder are open access (CC BY 4.0, except 02 which is CC BY-NC-ND 4.0 and is included unmodified), apart from papers 23 and 24 (licence not recorded).
- The RCBD analyses (01, 02) were run in a fresh app session because the RCBD dataset list did not refresh in the first session; their data are also in the `.sdproj`.
- Python checks need numpy, pandas and scipy only: `cd <folder>/scripts && python3 <script>.py`.
