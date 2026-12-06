# Independent check of paper 17 (Chinloy, Innes & Finney 1953): the one-third fraction and the model of Table 6. Base R only.
d <- read.csv('../data/Chinloy1953_sugar_cane_81_plots_one_third_fraction.csv', check.names = FALSE)
names(d) <- c('block', 'row', 'col', 'trt', 'n', 'p', 'k', 'b', 'm', 'yield'); for (v in c('block', 'n', 'p', 'k', 'b', 'm')) d[[v]] <- factor(d[[v]])
cat('plots:', nrow(d), ' blocks:', nlevels(d$block), ' plots per N x P x K combination:', unique(as.vector(table(d$n, d$p, d$k))), '\n')
cat('distinct treatments:', nrow(unique(d[c('n', 'p', 'k', 'b', 'm')])), ' (a one-third fraction of 3^5 = 243)\n')
fit <- lm(yield ~ block + n + p + k + b + m + n:p + n:k + n:b + n:m, d); print(anova(fit)); cat('rank of the Table 6 model =', fit$rank, '\n')
sat <- lm(yield ~ block + n * p * k * b * m, d); cat('rank of the saturated model =', sat$rank, 'of', nrow(d), 'plots; coefficients not estimable:', sum(is.na(coef(sat))), '\n')
cat('\nThe model of the app analysis (N x P x K, no blocks):\n'); print(anova(lm(yield ~ n * p * k, d)))
