# Independent check of paper 26 (Jones & Nachtsheim 2009): the split-plot ANOVA of Table 11 with two error terms. Base R only.
d <- read.csv('../data/JonesNachtsheim2009_steel_corrosion_24_bars_Table1.csv', check.names = FALSE)
d$run <- factor(d[['Furnace run (whole plot)']]); d$temp <- factor(d[['Temperature (C)']]); d$coat <- factor(d$Coating); d$y <- d[['Corrosion resistance']]
print(summary(aov(y ~ temp * coat + Error(run), d)), digits = 7)
cat('Total SS:', sum((d$y - mean(d$y))^2), '(paper 49638.6)\n')
cat('Paper: whole-plot error MS 4813.2, split-plot error MS 124.5 (s2w = (4813.2 - 124.5)/4 = 1172)\n')
