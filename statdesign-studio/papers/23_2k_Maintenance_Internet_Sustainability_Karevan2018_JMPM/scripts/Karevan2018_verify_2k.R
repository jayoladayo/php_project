# Independent check of paper 23 (Karevan 2018): the 2^3 analysis of the maintenance counts (Tables 1 to 3 and Figures 2 to 7). Base R only.
d <- read.csv('../data/Karevan2018_maintenance_activities_32_counts_Table1.csv', check.names = FALSE)
names(d) <- c('Expert', 'A', 'B', 'C', 'y')
for (v in c('A', 'B', 'C')) d[[v]] <- factor(d[[v]])
cat('Table 2 cell sums (1, a, b, ab, c, ac, bc, abc); printed 66 62 39 36 32 27 13 12\n')
s <- tapply(d$y, list(d$A, d$B, d$C), sum)
print(c(s[1,1,1], s[2,1,1], s[1,2,1], s[2,2,1], s[1,1,2], s[2,1,2], s[1,2,2], s[2,2,2]))
fit <- aov(y ~ A * B * C, d); a <- summary(fit)[[1]]
cat('\nTable 3 (printed: SS 5.28125 236.5312 442.5312 0.78125 0.03125 11.28125 0.28125, error 50.25 on 24, total 746.9687;\n         F 2.5223 112.97 211.35 0.3731 0.0149 5.3880 0.1343)\n')
print(data.frame(row.names = trimws(rownames(a)), df = a$Df, SS = round(a$`Sum Sq`, 5), MS = round(a$`Mean Sq`, 5), F = round(a$`F value`, 4), p = signif(a$`Pr(>F)`, 4)))
cat('total SS =', round(sum((d$y - mean(d$y))^2), 4), '; F(0.05; 1, 24) =', round(qf(0.95, 1, 24), 2), '(printed 4.26)\n')
cat('\nMeans from Table 1 against the means plotted in Figures 2 to 7 (read from the plots, about +/- 0.25):\n')
cmp <- function(lab, ours, plotted) print(data.frame(effect = lab, table1 = round(ours, 3), figure = plotted))
cmp(c('A1', 'A2'), tapply(d$y, d$A, mean), c(8.5, 7.5))            # Figure 5
cmp(c('B1', 'B2'), tapply(d$y, d$B, mean), c(10.25, 5.75))         # Figure 6
cmp(c('C1', 'C2'), tapply(d$y, d$C, mean), c(11.75, 4.25))         # Figure 7
bc <- tapply(d$y, list(d$B, d$C), mean); cmp(c('B1C1', 'B2C1', 'B1C2', 'B2C2'), as.vector(bc), c(15, 8.5, 5.5, 3))   # Figure 2
ac <- tapply(d$y, list(d$A, d$C), mean); cmp(c('A1C1', 'A2C1', 'A1C2', 'A2C2'), as.vector(ac), c(12, 11.5, 5, 3.5))  # Figure 3
ab <- tapply(d$y, list(d$A, d$B), mean); cmp(c('A1B1', 'A2B1', 'A1B2', 'A2B2'), as.vector(ab), c(11, 9.5, 6, 5.5))   # Figure 4
cat('grand mean from Table 1 =', round(mean(d$y), 4), '; grand mean of the plots = 8.0 (the horizontal line in Figures 5 to 7)\n')
