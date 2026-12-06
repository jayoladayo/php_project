# Independent check of paper 21 (Saleem 2025): the RCBD of Table 2 and the confounding comparisons of Tables 3 to 6. Base R only.
d <- read.csv('../data/Saleem2025_cotton_roots_40_plots_Table1.csv', check.names = FALSE)
names(d) <- c('Rep', 'Block', 'Trt', 'A', 'B', 'C', 'y'); d$ab <- d$A * d$B; d$ac <- d$A * d$C; d$bc <- d$B * d$C; d$abc <- d$A * d$B * d$C
cat('Table 1 row sums (printed 53 74 61 65 62 69 91 102):', tapply(d$y, d$Trt, sum)[c('(1)', 'c', 'b', 'bc', 'a', 'ac', 'ab', 'abc')], '\n')
cat('total SS =', sum((d$y - mean(d$y))^2), '(printed 781.775)\n')
f <- d; for (v in c('Rep', 'A', 'B', 'C')) f[[v]] <- factor(f[[v]])
cat('\n== Table 2: RCBD, the five replicates as blocks ==\n'); print(summary(aov(y ~ Rep + A * B * C, f)))
cat('Printed Table 2: replicate 15.65; A 126.025 (F 9.161); B 93.025 (6.762); C 46.225 (3.360); AB 99.225 (7.213); AC 99.225 (F 0.089); BC 1.225 (F 0.307); ABC 4.225 (F 0.801); error 385.15 on 28 (MS 13.755)\n')
cat('-> the F ratios agree with the sums of squares 1.225 (AC), 4.225 (BC) and 11.025 (ABC); the SS column printed for AC, BC and ABC is shifted by one row (and AC repeats the AB value)\n')
blk <- function(sign, rep_ = d$Rep) factor(paste(rep_, sign))
fit <- function(b, drop) { g <- d; g$Rep <- factor(g$Rep); g$Blk <- b; for (v in c('A', 'B', 'C')) g[[v]] <- factor(g[[v]])
  trt <- setdiff(c('A', 'B', 'C', 'A:B', 'A:C', 'B:C', 'A:B:C'), drop); fm <- as.formula(paste('y ~ Rep + Blk +', paste(trt, collapse = '+')))
  a <- anova(lm(fm, g)); t <- a[!(rownames(a) %in% c('Rep', 'Blk', 'Residuals')), ]; c(F = (sum(t$`Sum Sq`) / sum(t$Df)) / a['Residuals', 'Mean Sq'], MSE = a['Residuals', 'Mean Sq'], dfT = sum(t$Df), dfE = a['Residuals', 'Df']) }
cat('\n== Table 3: ABC confounded in every replicate (blocks of four) ==\n')
g <- f; g$Blk <- blk(d$abc); print(summary(aov(y ~ Rep + Blk + A + B + C + A:B + A:C + B:C, g)))
cat('Printed Table 3: Rep 15.65, Block/Rep 33.375 (5 df), treatments 369.95 (6 df, F 4.078), A 126.025 (8.336), B 93.025 (6.153), C 46.225 (3.057), AB 99.225 (6.563), AC 1.225 (0.081), BC 4.225 (0.279), error 362.8 on 24 (MS 15.116)\n')
cat('\n== Table 4: two blocks per replicate (F of the treatments and MSE) ==\n')
print(rbind(ABC = fit(blk(d$abc), 'A:B:C'), AC = fit(blk(d$ac), 'A:C'), AB = fit(blk(d$ab), 'A:B')), digits = 5)
cat('Printed: ABC 4.078 / 15.116; AC 4.127 / 15.333; AB 3.415 / 13.75\n')
cat('\n== Table 5: four blocks per replicate ==\n')
print(rbind(`AB, AC, BC` = fit(interaction(d$Rep, d$ab, d$ac), c('A:B', 'A:C', 'B:C')), `A, BC, ABC` = fit(interaction(d$Rep, d$A, d$bc), c('A', 'B:C', 'A:B:C'))), digits = 5)
cat('Printed: (AB, AC, BC) 3.695 / 18.2; (A, BC, ABC) 5.962 / 10.05. The MSE agree; F for (AB, AC, BC) is 3.795 here (a digit slip: 3.695 printed)\n')
cat('\n== Table 6: partial confounding, ABC and AB (or AC) in different replicates; the paper does not say which replicates ==\n')
eff <- list(ABC = d$abc, AB = d$ab, AC = d$ac)
part <- function(asg) { s <- rep(NA, 40); for (r in 1:5) s[d$Rep == paste0('R', r)] <- eff[[asg[r]]][d$Rep == paste0('R', r)]
  g <- f; g$Blk <- blk(s); a <- anova(lm(y ~ Rep + Blk + A + B + C + A:B + A:C + B:C + A:B:C, g)); trt <- intersect(c('A', 'B', 'C', 'A:B', 'A:C', 'B:C', 'A:B:C'), rownames(a))
  c(F = (sum(a[trt, 'Sum Sq']) / sum(a[trt, 'Df'])) / a['Residuals', 'Mean Sq'], MSE = a['Residuals', 'Mean Sq']) }
for (pr in list(c('AB', 'ABC'), c('AC', 'ABC'))) { res <- t(sapply(0:31, function(k) part(ifelse(bitwAnd(k, 2^(0:4)) > 0, pr[1], pr[2]))))
  cat(pr[1], 'and', pr[2], ': over all 32 allocations of the two effects to the five replicates the MSE ranges from', round(min(res[, 2]), 3), 'to', round(max(res[, 2]), 3), '; closest to the printed MSE:', round(res[which.min(abs(res[, 2] - c(13.835, 15.441)[match(pr[1], c('AB', 'AC'))])), 2], 3), '\n') }
cat('Printed: (AB, ABC) F 3.787, MSE 13.835; (AC, ABC) F 3.424, MSE 15.441: no allocation gives these values\n')
