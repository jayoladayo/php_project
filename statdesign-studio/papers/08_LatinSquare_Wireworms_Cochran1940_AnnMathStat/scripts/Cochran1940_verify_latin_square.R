# Independent check of paper 08 (Cochran 1940): the 5 x 5 Latin square on the raw counts and on sqrt(count + 1). Base R only.
d <- read.csv('../data/Cochran1940_wireworms_5x5_latin_square.csv', check.names = FALSE)
names(d) <- c('Row', 'Column', 'Trt', 'Count', 'Root'); for (v in c('Row', 'Column', 'Trt')) d[[v]] <- factor(d[[v]])
cat('Latin square:', all(table(d$Trt, d$Row) == 1) && all(table(d$Trt, d$Column) == 1), '\n')
cat('\nraw counts\n'); print(summary(aov(Count ~ Row + Column + Trt, d)))
cat('\nsqrt(count + 1)\n'); print(summary(aov(sqrt(Count + 1) ~ Row + Column + Trt, d)))
cat('\nPoisson model with row and column effects (the extension in the catalog)\n'); g <- glm(Count ~ Row + Column + Trt, family = poisson, data = d); print(anova(g, test = 'Chisq'))
