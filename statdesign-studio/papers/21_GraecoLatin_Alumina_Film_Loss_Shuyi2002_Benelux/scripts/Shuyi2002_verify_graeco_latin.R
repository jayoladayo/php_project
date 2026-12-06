# Independent check of paper 21 (Shuyi et al. 2002): the Graeco-Latin structure and the additive model. Base R only.
d <- read.csv('../data/Shuyi2002_optical_loss_16_runs_Table2.csv', check.names = FALSE)
f <- c('Argon', 'Oxygen', 'Power', 'Temperature'); for (v in f) d[[v]] <- factor(d[[v]]); y <- d[['Optical loss (dB/cm)']]
for (cb in combn(f, 2, simplify = FALSE)) cat(cb, ': distinct level pairs =', nrow(unique(d[cb])), ' (16 = every pair once)\n')
fit <- aov(y ~ Argon + Oxygen + Power + Temperature, d); print(summary(fit)); a <- summary(fit)[[1]]
cat(sprintf('total SS = %.5f (Table 3 prints 68.666); residual df = %d\n', sum(a[['Sum Sq']]), a['Residuals', 'Df']))
