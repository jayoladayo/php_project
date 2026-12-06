# StatDesign Studio – replication of twenty-nine published experimental-design papers

KFUPM Experimental Design, Group 4. App: https://boxwish.shinyapps.io/statdesign-studio/ (papers 01 to 09 run 15 November 2026; papers 10 to 15 added 22 November 2026 from the group's confirmation results; papers 16 to 30 added 6 December 2026 from the practice catalog, paper 25 not yet).

Each numbered folder holds one paper and has the same layout:

| Sub-folder | Contents |
|---|---|
| `paper/` | The open-access PDF, or a link file for the four large PDFs (03, 04, 05, 09) |
| `data/` | Labelled CSV(s) used in the app (full column names with units); `source_supplement/` keeps the authors' original file where there was one |
| `analysis/` | StatDesign Studio saved analyses (`.sdsa`), the app's ANOVA + assumption-check text, and the Python verification output |
| `scripts/` | Independent Python re-computation (`*_verify_*.py` + shared `doe_anova.py`) |
| `README.md` | Citation, licence, what the paper did, app settings, tally table, insights and additions |

`StatDesign_29_papers_all_datasets.sdproj` (this folder) reloads all thirty-two datasets into the app via *Open project*.

## Summary

| # | Design | Paper | App module | Do the values tally? | Main finding |
|---|---|---|---|---|---|
| 01 | RCBD | Tessema et al. 2022, PeerJ – potato varieties | RCBD | Yes, exactly (MS, σ²g, GCV, H²) | Total-yield row of the combined ANOVA does not match the supplement |
| 02 | RCBD | Maulana et al. 2020, Data in Brief – sweet potato genotypes | RCBD | Means yes; ANOVA only on √yield | Undisclosed √ transform; check-variety data stored as exact square roots |
| 03 | Latin square | Zhu et al. 2019, Materials – LVT milling | Latin Square | Force exact; roughness F's use error 0.008 not the printed 0.010 | Depth of cut drives cutting force |
| 04 | Latin square | Lu et al. 2025, Materials – pervious concrete | Latin Square | Permeability and 7-day yes; 28-day and tensile **no** | Paper's error SS wrong (copied / zero); significance reverses |
| 05 | Graeco-Latin square | Łaźniewska-Piekarczyk et al. 2026, Materials – SCC air voids | Graeco-Latin Square | Yes, all six ANOVAs exactly | Only w/b significant (air loss, micropores) |
| 06 | Factorial (3×4×4 in RCBD) | Carlos et al. 2026, PLOS ONE – cowpea Zn × Fe | Factorial | Yes, exactly | CV 0.23 % is implausible for field data; variance and independence checks fail |
| 07 | Factorial (4×4 in RCBD, 3 sites) | Yeshiwas et al. 2024, PLOS ONE – onion variety × N | Factorial (row/column) | Yes (means, CV 20.77 %, LSD 2.25) | Pooled model hides significant location × variety and location × N |
| 08 | 2^k (two 2³) | Pellei et al. 2026, Micromachines – CO₂ laser kerf | 2^k Factorial | Yes (SS and % contributions) | Interactions negligible on log scale; table copy errors |
| 09 | 2^k (2⁴, 2 replicates) | Pan & Lei 2025, Materials – Al₂O₃ ALD | 2^k Factorial | Yes (to rounding) | Lack of fit F = 82: against pure error every effect is significant |
| 10 | One sample | Uddin et al. 2023, Heliyon – groundwater pH | One sample | Yes, exactly (t = −9.52, df = 17) | Mean pH 7.67 is significantly below the 8.5 limit |
| 11 | k samples | Adawi et al. 2024, Medical Science Monitor – bond strength and aging | k samples | Table 2 gives F = 9.57; the printed F = 13.55 does not follow | Significant either way; the printed F is inconsistent with the paper's table (data rebuilt from means and SDs) |
| 12 | CRD | Chacrabati et al. 2013, Bangladesh J. Animal Science – broiler diets | CRD | Yes: everything printed agrees (means, SE, **); no F printed | Only plantain 0.5 % differs (data rebuilt from means and SEs) |
| 13 | RCBD | Yadeta 2024, J. Scientific Agriculture – vetch and oats | RCBD | Yes: means, CV 18.68 % and P agree; no F printed | Bonsa oats and the Bonsa + vetch mixture yield most; block structure assumed (data rebuilt) |
| 14 | Latin square | Bacharach, Chance & Middleton 1940, Biochemical Journal – diffusing factor | Latin Square | Yes, all three F ratios (0.172, 1.168, 3.910) | Order of injection has no effect; rabbits differ |
| 15 | Factorial (3×3×3 CRD) | Chan & Asrah 2026, EKST – fruit shelf life | Factorial | Yes (total SS 2522.1, whole ANOVA table) | Preservative and storage dominate; two interactions |
| 16 | Confounded 2³ (two layouts) | Dabdoub 2011, Iraqi J. Statistical Sciences – lentil dry weight | Confounded 2^k | Yes (confounding pattern, 6 of 7 and 7 of 7 contrasts) | ABC is lost under complete confounding and recovered under partial confounding |
| 17 | Fractional 2^(6-2) in blocks | Ríos et al. 2021, Engineering Reports – adding runs to a blocked fraction | Fractional Factorial | Yes (rank 4 → 7) | The block generators hide the interactions until runs are added |
| 18 | Fractional 2^(4-1) | Meylan et al. 2018, Lubricants – torque on textured cast iron | Fractional Factorial | Yes (I = ABCD, F = 16.96, p = 0.0259) | Only AB (= CD) is significant, and the alias cannot be resolved |
| 19 | Fractional 2^(6-2), repeated | Abd-Alrazzaq et al. 2018, JMMP – CNC spinning | Fractional Factorial | Pure error yes; the signs of ADEF and BCDF are +1, not −1, with the stated coding | Feed, spinning-ratio set and many interactions are significant |
| 20 | One-third fraction of 3^5 | Chinloy et al. 1953, J. Agricultural Science – sugar cane | Factorial (N × P × K only) | Design facts yes; Table 6 model not compared | Phosphate dominates; the paper's own model also needs blocks, B and M |
| 21 | Graeco-Latin 4×4 | Shuyi et al. 2002, IEEE/LEOS Benelux – optical loss | Graeco-Latin Square | Decisions yes; total SS 20.33 against the printed 68.666 | Nothing is significant; the printed total SS cannot be reproduced |
| 22 | Graeco-Latin 4×4 | Huang et al. 2025, Materials – cordierite ceramics | Graeco-Latin Square | Yes (holding time p = 0.0455 for the porosity) | The ranking of the factors changes between porosity and strength |
| 23 | Latin square 4×4 (two) | Eden & Fisher 1929, J. Agricultural Science – potato and potash | Latin Square | Fits done; the paper's tables are not in the pack | Potash is significant in both years |
| 24 | Latin square 5×5 | Cochran 1940, Annals of Mathematical Statistics – wireworms | Latin Square | Yes (12 residual df) | The decision changes from raw counts (p = 0.068) to sqrt(count + 1) (p = 0.020) |
| 26 | RCBD | Ryder 1981, Experimental Agriculture – groundnut | RCBD | Yes (block-3 residuals −1.12 and +1.30) | Swapping two plot labels moves p from 0.059 to 0.0001 |
| 27 | RCBD (104 varieties) | Gilmour et al. 1997, JABES – wheat serpentine | RCBD | RCBD done; 107 varieties in the file, not 108 | Varieties differ (p = 0.027), but the residuals show field structure |
| 28 | 2^k (2³, 2 replicates) | Chadha et al. 2022, JMMP – printed ABS patches | 2^k Factorial | Raw-scale means and pure error yes; the Box-Cox Table 4 not reproduced | Speed, temperature and speed × temperature are significant |
| 29 | Factorial 5×4 in RCBD | Piepho & Edmondson 2018, J. Agronomy and Crop Science – turnip | Factorial | Yes (df 4, 3, 12, 38) | Density, spacing and the interaction are significant |
| 30 | Split-plot | Yates 1935, JRSS Supplement – oats | Split-Plot | Yes (error df 10 and 45) | Nitrogen matters; variety and the interaction do not |

## Notes
- The mix of papers 01 to 09 is RCBD 2, Latin square 2, Graeco-Latin 1, factorial 2, 2^k 2. Papers 10 to 15 add one sample 1, k samples 1, CRD 1, RCBD 1, Latin square 1 and factorial 1.
- Papers 11, 12 and 13 publish only summary statistics (means and SDs, means and SEs, treatment means and CV), so their data are **reconstructions** that reproduce those statistics exactly; only the F test and the means are checked, not the authors' raw data. Papers 10, 14 and 15 use the authors' own raw data.
- Papers 10 to 30 carry no PDF (the DOI or paper link opens the paper); their licences were not recorded. Their checks are base-R scripts (`Rscript`), not Python.
- Papers 16 to 30 come from the practice catalog (`DOE_Practice_Catalog`) and its pack. The paper PDFs were not available, so the tally of these papers is against the numbers the catalog states, not against the printed tables; where the catalog gives no number the table says *Not compared*. Paper 25 (Sitzmann et al. 2024, soil incubation, Dryad workbook) is missing because the workbook could not be downloaded.
- Three discrepancies with the catalog were found: ADEF and BCDF are +1 (not −1) in paper 19 with the coding it states; the serpentine file of paper 27 has 107 distinct varieties (not 108); the total sum of squares of paper 21 is 20.33 (the printed Table 3 gives 68.666, as the catalog notes).
- Paper 20 is a three-level fraction; the pages do not fit blocks of it, so the app analysis is the N × P × K factorial and the Table 6 model is fitted in the R check.
- The mix of papers 16 to 30: confounded 1, fractional 3, factorial 2 (one a three-level fraction), Graeco-Latin 2, Latin square 2, RCBD 2, 2^k 1 and split-plot 1.
- All papers are open access (CC BY 4.0, except 02 which is CC BY-NC-ND 4.0 and is included unmodified).
- The RCBD analyses (01, 02) were run in a fresh app session because the RCBD dataset list did not refresh in the first session; their data are also in the `.sdproj`.
- Python checks need numpy, pandas and scipy only: `cd <folder>/scripts && python3 <script>.py`.
