# Independent check of paper 07 (Gilmour, Cullis & Verbyla 1997): the replicate structure, the RCBD and a look at the field pattern. Base R only.
a <- read.csv('../data/Gilmour1997_serpentine_all_330_plots.csv', check.names = FALSE)
t <- table(a$Variety, a$Replicate); cat('plots:', nrow(a), ' distinct varieties:', nrow(t), '(the catalog says 108)\n'); print(table(t))
cat('varieties with more than one plot in a replicate:', paste(rownames(t)[rowSums(t > 1) > 0], collapse = ', '), '\n')
d <- read.csv('../data/Gilmour1997_serpentine_RCBD_104_varieties_312_plots.csv', check.names = FALSE); cat('\nRCBD part:', nrow(d), 'plots,', length(unique(d$Variety)), 'varieties, one plot per variety in each replicate:', all(table(d$Variety, d$Replicate) == 1), '\n')
d$Variety <- factor(d$Variety); d$Replicate <- factor(d$Replicate); fit <- lm(Yield ~ Replicate + Variety, d); print(anova(fit))
d$res <- resid(fit); cat('\nMean residual by replicate and field column (a pattern here is what the spatial analysis models):\n'); print(round(tapply(d$res, d$Column, mean), 1))
cat('correlation of the residual with the field column:', round(cor(d$res, d$Column), 3), ' with the row:', round(cor(d$res, d$Row), 3), '\n')
