# Independent check of paper 15 (Meylan, Saeidi & Wasmer 2018): I = ABCD, the alias AB = CD and the reduced model A + B + C + AB. Base R only.
d <- read.csv('../data/Meylan2018_textured_cast_iron_torque_8_runs_Table2.csv', check.names = FALSE)
hi <- function(v) ifelse(v == max(v), 1, -1)
A <- hi(d[[3]]); B <- hi(d[[4]]); C <- hi(d[[5]]); D <- hi(d[[6]]); y <- d[[7]]
cat('ABCD =', unique(A * B * C * D), ' (I = +ABCD, resolution IV);  AB identical to CD:', all(A * B == C * D), '\n')
fit <- lm(y ~ A + B + C + A:B); print(anova(fit))
cat(sprintf('AB (= CD): F(1, 3) = %.2f, p = %.4f (catalog: 16.96 and 0.0259)\n', anova(fit)['A:B', 'F value'], anova(fit)['A:B', 'Pr(>F)']))
