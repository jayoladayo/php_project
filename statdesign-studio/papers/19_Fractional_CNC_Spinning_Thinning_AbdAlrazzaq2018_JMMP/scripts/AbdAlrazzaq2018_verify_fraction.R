# Independent check of paper 19 (Abd-Alrazzaq, Ahmed & Younes 2018): the generators of the 2^(6-2) fraction and the pure error of the 16 repeated settings. Base R only.
d <- read.csv('../data/AbdAlrazzaq2018_CNC_spinning_32_runs_TableA1.csv', check.names = FALSE)
hi <- function(v) ifelse(v == max(v), 1, -1)
M <- cbind(A = hi(d[[2]]), B = hi(d[[3]]), C = hi(d[[4]]), D = hi(d[[5]]), E = hi(d[[6]]), F = ifelse(d$Lubrication == 'with', 1, -1))   # without = -1, with = +1
w <- function(s, M) apply(M[, strsplit(s, '')[[1]], drop = FALSE], 1, prod)
for (s in c('ABCE', 'ADEF', 'BCDF')) cat(s, '=', unique(w(s, M)), '(catalog: ABCE = +1, ADEF = -1, BCDF = -1)\n')
M2 <- M; M2[, 'F'] <- -M2[, 'F']; cat('with the lubrication coding reversed (without = +1):', paste(c('ABCE', 'ADEF', 'BCDF'), sapply(c('ABCE', 'ADEF', 'BCDF'), function(s) unique(w(s, M2))), sep = ' = '), '\n')
cat('distinct settings:', nrow(unique(M)), ' runs:', nrow(M), '\n')
y <- d[['Maximum thinning (%)']]; g <- apply(M, 1, paste, collapse = ','); pe <- sum(tapply(y, g, function(v) sum((v - mean(v))^2)))
cat(sprintf('pure error SS = %.5f on %d df (catalog: 109.02395 on 16)\n', pe, length(y) - length(unique(g))))
print(anova(lm(y ~ (A + B + C + D + E + F)^2, data = as.data.frame(M))))
