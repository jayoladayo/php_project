# Independent check of paper 23 (Eden & Fisher 1929): each 4 x 4 Latin square and its additive ANOVA. Base R only.
for (f in c('EdenFisher1929_potato_1925a_4x4_latin_square.csv', 'EdenFisher1929_potato_1926a_4x4_latin_square.csv')) {
  d <- read.csv(file.path('../data', f), check.names = FALSE); cat('\n##', f, '\n')
  names(d) <- c('Row', 'Column', 'Trt', 'Yield'); for (v in c('Row', 'Column', 'Trt')) d[[v]] <- factor(d[[v]])
  cat('every treatment once in every row and column:', all(table(d$Trt, d$Row) == 1) && all(table(d$Trt, d$Column) == 1), '\n')
  print(summary(aov(Yield ~ Row + Column + Trt, d))); print(tapply(d$Yield, d$Trt, mean)) }
