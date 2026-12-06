# StatDesign Studio – replication of twenty-five published experimental-design papers

KFUPM Experimental Design, Group 4. App: https://boxwish.shinyapps.io/statdesign-studio/ (papers 03, 04, 10, 12, 13, 16, 17 run 15 November 2026; papers 01, 02, 05, 08, 14 added 22 November 2026 from the group's confirmation results; papers 06, 07, 09, 11, 15, 18, 21, 23, 24, 25 added 6 December 2026 from the practice catalog; papers 19, 20 and 22 added 6 December 2026 from PDFs supplied by the group).

Each numbered folder holds one paper and has the same layout:

| Sub-folder | Contents |
|---|---|
| `paper/` | The open-access PDF, or a link file for the two large PDFs (12, 17) |
| `data/` | Labelled CSV(s) used in the app (full column names with units); `source_supplement/` keeps the authors' original file where there was one |
| `analysis/` | StatDesign Studio saved analyses (`.sdsa`), the app's ANOVA + assumption-check text, and the Python verification output |
| `scripts/` | Independent Python re-computation (`*_verify_*.py` + shared `doe_anova.py`) |
| `README.md` | Citation, licence, what the paper did, app settings, tally table, insights and additions |

`StatDesign_25_papers_all_datasets.sdproj` (this folder) reloads all twenty-seven datasets into the app via *Open project*.

## Summary

| # | Design | Paper | App module | Do the values tally? | Main finding |
|---|---|---|---|---|---|
| 01 | One sample | Uddin et al. 2023, Heliyon – groundwater pH | One sample | Yes, exactly (t = −9.52, df = 17) | Mean pH 7.67 is significantly below the 8.5 limit |
| 02 | CRD | Chacrabati et al. 2013, Bangladesh J. Animal Science – broiler diets | CRD | Yes: everything printed agrees (means, SE, **); no F printed | Only plantain 0.5 % differs (data rebuilt from means and SEs) |
| 03 | RCBD | Tessema et al. 2022, PeerJ – potato varieties | RCBD | Yes, exactly (MS, σ²g, GCV, H²) | Total-yield row of the combined ANOVA does not match the supplement |
| 04 | RCBD | Maulana et al. 2020, Data in Brief – sweet potato genotypes | RCBD | Means yes; ANOVA only on √yield | Undisclosed √ transform; check-variety data stored as exact square roots |
| 05 | RCBD | Yadeta 2024, J. Scientific Agriculture – vetch and oats | RCBD | Yes: means, CV 18.68 % and P agree; no F printed | Bonsa oats and the Bonsa + vetch mixture yield most; block structure assumed (data rebuilt) |
| 06 | RCBD | Ryder 1981, Experimental Agriculture – groundnut | RCBD | Yes (block-3 residuals −1.12 and +1.30) | Swapping two plot labels moves p from 0.059 to 0.0001 |
| 07 | RCBD (104 varieties) | Gilmour et al. 1997, JABES – wheat serpentine | RCBD | RCBD done; 107 varieties in the file, not 108 | Varieties differ (p = 0.027), but the residuals show field structure |
| 08 | Latin square | Bacharach, Chance & Middleton 1940, Biochemical Journal – diffusing factor | Latin Square | Yes, all three F ratios (0.172, 1.168, 3.910) | Order of injection has no effect; rabbits differ |
| 09 | Latin square 5×5 | Cochran 1940, Annals of Mathematical Statistics – wireworms | Latin Square | Yes (12 residual df) | The decision changes from raw counts (p = 0.068) to sqrt(count + 1) (p = 0.020) |
| 10 | Graeco-Latin square | Łaźniewska-Piekarczyk et al. 2026, Materials – SCC air voids | Graeco-Latin Square | Yes, all six ANOVAs exactly | Only w/b significant (air loss, micropores) |
| 11 | Graeco-Latin 4×4 | Huang et al. 2025, Materials – cordierite ceramics | Graeco-Latin Square | Yes (holding time p = 0.0455 for the porosity) | The ranking of the factors changes between porosity and strength |
| 12 | Factorial (3×4×4 in RCBD) | Carlos et al. 2026, PLOS ONE – cowpea Zn × Fe | Factorial | Yes, exactly | CV 0.23 % is implausible for field data; variance and independence checks fail |
| 13 | Factorial (4×4 in RCBD, 3 sites) | Yeshiwas et al. 2024, PLOS ONE – onion variety × N | Factorial (row/column) | Yes (means, CV 20.77 %, LSD 2.25) | Pooled model hides significant location × variety and location × N |
| 14 | Factorial (3×3×3 CRD) | Chan & Asrah 2026, EKST – fruit shelf life | Factorial | Yes (total SS 2522.1, whole ANOVA table) | Preservative and storage dominate; two interactions |
| 15 | Factorial 5×4 in RCBD | Piepho & Edmondson 2018, J. Agronomy and Crop Science – turnip | Factorial | Yes (df 4, 3, 12, 38) | Density, spacing and the interaction are significant |
| 16 | 2^k (two 2³) | Pellei et al. 2026, Micromachines – CO₂ laser kerf | 2^k Factorial | Yes (SS and % contributions) | Interactions negligible on log scale; table copy errors |
| 17 | 2^k (2⁴, 2 replicates) | Pan & Lei 2025, Materials – Al₂O₃ ALD | 2^k Factorial | Yes (to rounding) | Lack of fit F = 82: against pure error every effect is significant |
| 18 | 2^k (2³, 2 replicates) | Chadha et al. 2022, JMMP – printed ABS patches | 2^k Factorial | Yes (means and pure error; Table 4 is Box-Cox and has no catalog values) | Speed, temperature and speed × temperature are significant |
| 19 | 2^k (2³, 4 repeats) | Karevan 2018, J. Modern Processes in Manufacturing and Production – internet maintenance | 2^k Factorial | Tables 2 and 3 yes (exact); the means plotted in Figures 2 to 7 no | Splitter, snipping method and their interaction matter; the figures do not match Table 1 |
| 20 | 2^k (2³ in two blocks) | Dornelles et al. 2021, IEOM Conference – CNC shaft machining | 2^k Factorial | Yes, every number of Table 3 (blocks, effects, error 1.938 on 7 df) | Depth of cut and feed rate matter, with feed × depth and feed × radius interactions |
| 21 | Confounded 2³ (two layouts) | Dabdoub 2011, Iraqi J. Statistical Sciences – lentil dry weight | Confounded 2^k | Yes (confounding pattern, 6 of 7 and 7 of 7 contrasts) | ABC is lost under complete confounding and recovered under partial confounding |
| 22 | Confounded 2³ (ABC in 5 replicates) | Saleem 2025, Al-Qadisiyah J. Administrative and Economic Sciences – cotton roots | Confounded 2^k | Partly: Tables 2 to 5 reproduce except three misprints; Table 6 (partial confounding) cannot be rebuilt | Confounding the non-significant ABC costs little; confounding the significant AB loses information |
| 23 | Fractional 2^(6-2) in blocks | Ríos et al. 2021, Engineering Reports – adding runs to a blocked fraction | Fractional Factorial | Yes (rank 4 → 7) | The block generators hide the interactions until runs are added |
| 24 | Fractional 2^(4-1) | Meylan et al. 2018, Lubricants – torque on textured cast iron | Fractional Factorial | Yes (I = ABCD, F = 16.96, p = 0.0259) | Only AB (= CD) is significant, and the alias cannot be resolved |
| 25 | Split-plot | Yates 1935, JRSS Supplement – oats | Split-Plot | Yes (error df 10 and 45) | Nitrogen matters; variety and the interaction do not |

## Notes
- The papers are numbered in the order of the app's design groups (one sample, CRD, RCBD, Latin square, Graeco-Latin square, factorial, 2^k, confounded, fractional, split-plot), so the cards read 01 to 25 in sequence in the default view and in the table above.
- Papers 03, 04, 10, 12, 13, 16, 17 were run on 15 November 2026 (Python checks); 01, 02, 05, 08, 14 are the group's confirmation papers (22 November 2026); 06, 07, 09, 11, 15, 18, 21, 23, 24, 25 come from the practice catalog; 19, 20 and 22 were supplied as PDFs.
- Papers 02 and 05 publish only summary statistics (means and SEs, treatment means and CV), so their data are **reconstructions** that reproduce those statistics exactly; only the F test and the means are checked, not the authors' raw data. Papers 01, 08, 14 use the authors' own raw data.
- The checks of papers 03, 04, 10, 12, 13, 16, 17 are Python scripts (`python3`; numpy, pandas and scipy only); the others are base-R scripts (`Rscript`).
- The practice-catalog papers (06, 07, 09, 11, 15, 18, 21, 23, 24, 25) were checked against the numbers the catalog states, not the printed tables; where the catalog gives no number the table says *Not compared*. Their PDFs are not included (the DOI or paper link opens the paper). Papers 19, 20 and 22 keep the PDF the group supplied (licence not recorded) and were checked against their printed tables: 20 reproduces every number of its Table 3; 19 reproduces Tables 2 and 3 but the means plotted in its Figures 2 to 7 do not match its Table 1; 22 reproduces Tables 2 to 5 except three misprints, but not the partial-confounding Table 6.
- One discrepancy with the catalog was found: the serpentine file of paper 07 has 107 distinct varieties (not 108).
- All papers with a PDF in their folder are open access (CC BY 4.0, except 04 which is CC BY-NC-ND 4.0 and is included unmodified), apart from the three supplied PDFs.
- The RCBD analyses of papers 03 and 04 were run in a fresh app session because the RCBD dataset list did not refresh in the first session; their data are also in the `.sdproj`.
- Python checks need numpy, pandas and scipy only: `cd <folder>/scripts && python3 <script>.py`.
