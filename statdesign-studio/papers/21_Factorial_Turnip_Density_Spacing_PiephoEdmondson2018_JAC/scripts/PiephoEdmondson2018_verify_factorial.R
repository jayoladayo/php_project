# Independent check of paper 21 (Piepho & Edmondson 2018): the density x spacing factorial in three blocks. Base R only.
d <- read.csv('../data/PiephoEdmondson2018_turnip_60_plots_log_yield.csv', check.names = FALSE)
for (v in c('Block', 'Density', 'Spacing')) d[[v]] <- factor(d[[v]]); print(table(d$Density, d$Spacing))
a <- anova(lm(`Log yield` ~ Block + Density * Spacing, d)); print(a)
cat('expected df: density 4, spacing 3, interaction 12, error 38; found (block first):', paste(a[['Df']], collapse = ', '), '\n')
print(round(tapply(d[['Log yield']], list(d$Density, d$Spacing), mean), 2))   # the response across spacing at each density
