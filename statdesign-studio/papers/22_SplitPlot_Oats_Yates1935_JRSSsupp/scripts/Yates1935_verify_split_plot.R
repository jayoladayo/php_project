# Independent check of paper 22 (Yates 1935): the split-plot ANOVA with its two error terms. Base R only.
d <- read.csv('../data/Yates1935_oats_72_subplots_split_plot.csv', check.names = FALSE)
d$Block <- factor(d$Block); d$Variety <- factor(d$Variety); d$N <- factor(d[['Nitrogen (cwt/acre)']]); d$y <- d[['Yield (quarter-lb per subplot)']]
fit <- aov(y ~ Variety * N + Error(Block/Variety), d); print(summary(fit))
cat('error df: whole plots 10, subplots 45 (catalog)\n')
cat('\nGrain in lb per subplot is the same data divided by 4:', all(abs(d[['Grain (lb per subplot)']] - d$y / 4) < 1e-9), '\n')
