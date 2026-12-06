# Independent check of paper 23 (Chadha et al. 2022): the full 2^3 analysis of the force at failure, raw scale. Base R only.
d <- read.csv('../data/Chadha2022_printed_ABS_patches_16_specimens_Tables2_3.csv', check.names = FALSE)
names(d)[3:6] <- c('S', 'R', 'T', 'Force'); for (v in c('S', 'R', 'T')) d[[v]] <- factor(d[[v]], levels = sort(unique(d[[v]])))
print(tapply(d$Force, d$S, mean))   # catalog: 2122.50 at 10 mm/s and 1843.25 at 50 mm/s
fit <- aov(Force ~ S * R * T, d); print(summary(fit)); cat('pure error SS =', sum(resid(fit)^2), 'on', df.residual(fit), 'df (catalog: 21,382 on 8)\n')
cat('\nThe paper reports a Box-Cox transformation for its Table 4 p-values; it is not reproduced here.\n')
