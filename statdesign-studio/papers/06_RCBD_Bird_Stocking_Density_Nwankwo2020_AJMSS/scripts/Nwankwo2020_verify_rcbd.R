# Independent check of paper 06 (Nwankwo & Onah 2020): the RCBD ANOVA of Table 9 with age as the block. Base R only.
d <- read.csv('../data/Nwankwo2020_bird_weight_gain_36_means_Table1.csv', check.names = FALSE)
d$age <- factor(d[['Age (weeks)']]); d$dens <- factor(d[['Stocking density']]); d$y <- d[['Weight gain (average)']]
print(summary(aov(y ~ age + dens, d)), digits = 6)
cat('Paper, Table 9: stocking density SS 3.83, MS 0.765, F 1.423, p 0.25; age SS 83.43, MS 16.685, F 31.029, p 5.93e-10; residuals SS 13.44, MS 0.538 (25 df)\n')
