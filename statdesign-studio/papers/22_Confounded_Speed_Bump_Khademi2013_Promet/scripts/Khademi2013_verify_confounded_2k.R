# Independent check of paper 22 (Khademi et al. 2013): 2^4 in two day-blocks, ABCD confounded. Base R only.
d <- read.csv('../data/Khademi2013_speed_bump_48_runs_Table2.csv', check.names = FALSE)
d$day <- factor(d$Block); d$y <- d[['Time to the stop point (s)']]
cat('ABCD sign by day (all of one sign on each day = completely confounded):\n'); print(table(d$A * d$B * d$C * d$D, d$day))
cat('\nFull factorial model (14 estimable effects), the model of the app:\n')
print(anova(lm(y ~ day + (A + B + C + D)^3, d)), digits = 6)
cat('\nReduced model day + B + C + D + BC (the model of Table 4 of the paper):\n')
print(anova(lm(y ~ day + B + C + D + B:C, d)), digits = 6)
cat('\nPaper, Table 4 (52 observations, with four centre points): SS B 114.25, C 88.25, D 5.53, BC 14.35; F 133.21, 102.90, 6.45, 16.74; residual MS 0.86 on 45 df\n')
