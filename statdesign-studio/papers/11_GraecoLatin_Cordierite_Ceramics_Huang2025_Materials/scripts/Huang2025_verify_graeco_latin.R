# Independent check of paper 11 (Huang et al. 2025): the Graeco-Latin structure and the ANOVA of porosity and strength. Base R only.
d <- read.csv('../data/Huang2025_cordierite_16_runs_Table2.csv', check.names = FALSE)
f <- c('Sintering temperature (°C)', 'Holding time (h)', 'Pore former (%)', 'Sintering aid (%)'); for (v in f) d[[v]] <- factor(d[[v]])
for (cb in combn(f, 2, simplify = FALSE)) cat(cb, ': distinct level pairs =', nrow(unique(d[cb])), '\n')
names(d)[match(f, names(d))] <- c('T', 'H', 'P', 'S')
for (r in c('Porosity (%)', 'Compressive strength (MPa)')) { cat('\n##', r, '\n'); print(summary(aov(d[[r]] ~ T + H + P + S, d))) }
cat('\nCatalog: porosity, holding time p = 0.0455 with 3 residual df.\n')
