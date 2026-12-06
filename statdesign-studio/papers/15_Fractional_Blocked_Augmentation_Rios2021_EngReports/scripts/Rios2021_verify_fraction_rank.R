# Independent check of paper 15 (Rios et al. 2021): the defining relation of the 16 initial runs and the rank of the model matrix before and after the added runs. Base R only.
d <- read.csv('../data/Rios2021_blocked_fraction_26_runs_Table4.csv', check.names = FALSE)
i <- d$Stage == 'initial'; f <- c('A', 'B', 'C', 'D', 'E', 'F'); M <- as.matrix(d[i, f])
for (len in 2:6) for (cb in combn(6, len, simplify = FALSE)) { v <- apply(M[, cb, drop = FALSE], 1, prod); if (length(unique(v)) == 1) cat('defining word', paste(f[cb], collapse = ''), '= +1\n') }
X <- function(x) cbind(1, x[['A×B (AB)']], x[['A×C (AC)']], x[['A×D (AD)']], x[['Noise 1 (Z1)']], x[['Noise 2 (Z2)']], x[['Noise 3 (Z3)']])
cat('rank of [1, AB, AC, AD, Z1, Z2, Z3]: initial 16 runs =', qr(X(d[i, ]))$rank, '; with the 10 added runs =', qr(X(d))$rank, '(catalog: 4 and 7)\n')
B <- model.matrix(~ factor(Block), d[i, ]); cat('block df in the initial design =', qr(B)$rank - 1, '\n')
cat('2FI columns confounded with the 8 initial blocks:', sum(sapply(combn(6, 2, simplify = FALSE), function(cb) { v <- M[, cb[1]] * M[, cb[2]]; r <- v - B %*% solve(crossprod(B), crossprod(B, v)); sum(r^2) < 1e-9 })), 'of 15\n')
y <- d[i, 'Response (simulated)']; print(anova(lm(y ~ A + B + C + D + E + F, data = as.data.frame(M))))
