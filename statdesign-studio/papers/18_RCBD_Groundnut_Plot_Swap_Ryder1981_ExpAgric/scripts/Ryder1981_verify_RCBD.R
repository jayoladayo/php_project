# Independent check of paper 18 (Ryder 1981): the additive RCBD, the residuals in block 3 and the swap sensitivity analysis. Base R only.
pub <- read.csv('../data/Ryder1981_groundnut_24_plots_published.csv', check.names = FALSE); sw <- read.csv('../data/Ryder1981_groundnut_24_plots_block3_A_B_swapped_hypothesis.csv', check.names = FALSE)
for (nm in c('pub', 'sw')) { d <- get(nm); d$Block <- factor(d$Block); d$Variety <- factor(d$Variety); fit <- lm(`Dry yield (kg/plot)` ~ Block + Variety, d)
  cat('\n##', if (nm == 'pub') 'published values' else 'A and B swapped in block 3', '\n'); print(anova(fit))
  r <- setNames(round(resid(fit), 3), paste(d$Block, d$Variety)); cat('largest |residuals|:\n'); print(head(sort(abs(r), decreasing = TRUE), 4)) }
d <- pub; d$Block <- factor(d$Block); d$Variety <- factor(d$Variety); r <- resid(lm(`Dry yield (kg/plot)` ~ Block + Variety, d))
cat('\nblock 3, variety A residual:', round(r[d$Block == 'B3' & d$Variety == 'A'], 3), '; variety B residual:', round(r[d$Block == 'B3' & d$Variety == 'B'], 3), '\n')
