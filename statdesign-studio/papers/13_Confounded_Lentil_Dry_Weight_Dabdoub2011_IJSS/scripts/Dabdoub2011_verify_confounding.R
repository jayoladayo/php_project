# Independent check of paper 13 (Dabdoub 2011): which effect is confounded with the blocks in each replicate, and the ANOVA with the 14 blocks. Base R only.
for (f in c('Dabdoub2011_lentil_complete_confounding_7_replicates.csv', 'Dabdoub2011_lentil_partial_confounding_7_replicates.csv')) {
  d <- read.csv(file.path('../data', f), check.names = FALSE); y <- d[['Dry weight (mg per 10 plants)']]; d$Block <- factor(d$Block)
  cat('\n##', f, '\n')
  for (r in unique(d$Replicate)) { s <- d[d$Replicate == r, ]; s$Block <- droplevels(s$Block)
    cst <- function(v) all(tapply(v, s$Block, function(z) length(unique(z))) == 1)   # constant inside every block = confounded
    cat(r, ': ABC confounded =', cst(s$A * s$B * s$C), ' AC confounded =', cst(s$A * s$C), '\n') }
  fit <- lm(y ~ Block + A * B * C, d); print(anova(fit))
  cat('Not estimable (aliased with the blocks):', paste(names(which(is.na(coef(fit)))), collapse = ', '), '\n') }
d <- read.csv('../data/Dabdoub2011_lentil_complete_confounding_7_replicates.csv', check.names = FALSE)
cat('\nData correction: replicate 5, block 2 total =', sum(d[d$Block == 'R5 B2', 'Dry weight (mg per 10 plants)']), '(printed block total 24.9; abc = 2.2, not 8.7)\n')
