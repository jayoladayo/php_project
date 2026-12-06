# Independent check of paper 24 (Dornelles et al. 2021): the 2^3 analysis of the shaft shape error in two blocks (Tables 2 and 3). Base R only.
d <- read.csv('../data/Dornelles2021_shaft_shape_error_16_shafts_Table2.csv', check.names = FALSE)
names(d) <- c('Std', 'Trial', 'Block', 'F', 'D', 'R', 'y')
for (v in c('Block', 'F', 'D', 'R')) d[[v]] <- factor(d[[v]])
fit <- aov(y ~ Block + F * D * R, d); a <- summary(fit)[[1]]
cat('Table 3 of the paper: Blocks 7.563 (F 27.320, p 0.001); Feed 10.563 (38.160, 0.000); Depth 105.063 (379.580, 0.000); Radius 0.562 (2.030, 0.197);\n')
cat('  Feed*Depth 7.562 (27.320, 0.001); Feed*Radius 3.063 (11.060, 0.013); Depth*Radius 0.063 (0.230, 0.649); Feed*Depth*Radius 0.563 (2.030, 0.197);\n')
cat('  Error 1.938 on 7 df (MS 0.277); total 136.938 on 15 df\n\n')
print(data.frame(row.names = trimws(rownames(a)), df = a$Df, SS = round(a$`Sum Sq`, 4), MS = round(a$`Mean Sq`, 4), F = round(a$`F value`, 3), p = round(a$`Pr(>F)`, 4)))
cat('total SS =', round(sum((d$y - mean(d$y))^2), 4), 'on', nrow(d) - 1, 'df\n')
cat('\nMeans by level (feed 10/30, depth 30/50, radius 1/3):\n'); print(tapply(d$y, d$F, mean)); print(tapply(d$y, d$D, mean)); print(tapply(d$y, d$R, mean))
cat('Feed x depth cell means:\n'); print(tapply(d$y, list(d$F, d$D), mean))
