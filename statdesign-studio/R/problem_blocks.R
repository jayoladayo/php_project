# Problem Sets, Chapter 4: designs with blocking factors (randomized complete block,
# Latin square and Graeco-Latin square). The ANOVA comes first and its assumptions are checked on
# the residuals after the test. When one fails, the course's rank test replaces it: Friedman for an
# RCBD, and Quade's test for the squares (remove the blocking factors, rank what is left), followed
# by Dunn's test (Holm adjustment) or the Wilcoxon rank-sum test (Bonferroni adjustment).
# Plain R with no Shiny, so it can be tested on its own.

PS_BLOCK_KINDS <- c("rcbd", "latin", "glsd")
# Chapter 5: factorial designs, in a completely randomized layout, in blocks (RCBD), or in a
# Latin or Graeco-Latin square (R/problem_factorial.R).
PS_FACT_KINDS <- c("fact", "factb", "factc", "factl", "factg", "split")   # "split": split-plot designs (R/problem_split.R)
PS_MULTI_KINDS <- c("k", PS_BLOCK_KINDS, PS_FACT_KINDS)
ps_multi <- function(kind) length(kind) == 1 && !is.na(kind) && kind %in% PS_MULTI_KINDS
ps_is_fact <- function(kind) length(kind) == 1 && !is.na(kind) && kind %in% PS_FACT_KINDS

ps_param_name <- function(kind, test = "anova") switch(kind,
  k = if (identical(test, "welch")) "Welch ANOVA" else "CRD ANOVA (F test)",
  rcbd = "RCBD ANOVA (F test)", latin = "LSD ANOVA (F test)", glsd = "GLSD ANOVA (F test)",
  fact = "CRD ANOVA (F test)", factb = "RCBD ANOVA (F test)", factc = "Blocked 2^k ANOVA (F test)", factl = "LSD ANOVA (F test)", factg = "GLSD ANOVA (F test)",
  split = "Split-plot ANOVA (F test)")
ps_model_name <- function(kind) switch(kind, k = "one-way (CRD)", rcbd = "RCBD", latin = "Latin square", glsd = "Graeco-Latin square",
                                       fact = "factorial CRD", factb = "factorial RCBD", factc = "confounded 2^k in blocks", factl = "factorial Latin square", factg = "factorial Graeco-Latin square", split = "split-plot")
ps_np_test <- function(kind) switch(kind, k = "kw", rcbd = "friedman", fact = "kwf", factb = "friedmanf", factc = , factl = , factg = "quadef", split = "splitrank", "quade")
ps_np_name <- function(kind) switch(kind, k = "Kruskal-Wallis test", rcbd = "Friedman test", fact = "Kruskal-Wallis test (factorial)",
                                    factb = "Friedman test (factorial RCBD)", factc = "Quade's test (blocks removed)", split = "Rank-transform ANOVA (split-plot)", "Quade's test")
ps_np_short <- function(kind) switch(kind, k = "Kruskal-Wallis", rcbd = "Friedman", fact = "Kruskal-Wallis", factb = "Friedman", split = "Rank-transform", "Quade")

ps_block_terms <- function(kind) switch(kind, rcbd = c("treatment", "block"),
  latin = c("treatment", "row", "column"), glsd = c("treatment", "row", "column", "greek"))
ps_nuisance <- function(kind) setdiff(ps_block_terms(kind), "treatment")
ps_block_formula <- function(kind) stats::as.formula(paste("y ~", paste(ps_block_terms(kind), collapse = " + ")))

# The fitted model whose residuals are checked: the observed data only (no estimated values).
ps_model_fit <- function(kind, st, d = st$d) {
  if (identical(kind, "split") && "block" %in% st$facs) return(stats::lm(ps_split_formula(st), data = d))   # the subplot residuals (the whole plots are a factor)
  if (ps_is_fact(kind)) return(stats::lm(ps_fact_formula(kind, st), data = d))
  if (kind %in% PS_BLOCK_KINDS) stats::lm(ps_block_formula(kind), data = d) else stats::lm(y ~ treatment, data = d)
}

ps_term_label <- function(kind, term, meta) {
  role <- switch(term, treatment = "treatments",
                 block = "blocks", row = "rows", column = "columns", greek = "Greek letters")
  sprintf("%s (%s)", ucfirst(ps_lab(meta, term)), role)
}
ps_ss_name <- function(term) switch(term, treatment = "SS_Treatments", block = "SS_Blocks", row = "SS_Rows", column = "SS_Columns", greek = "SS_Greek")

# Least squares estimate of missing observations (RCBD and squares): iterate fitted values
# until they settle, which gives the textbook formula for one missing value.
ps_fill_missing <- function(kind, st) {
  miss <- st$missing
  if (is.null(miss) || !nrow(miss) || !kind %in% c("rcbd", "latin", "glsd")) return(NULL)
  d <- st$d; terms <- ps_block_terms(kind)
  dd <- data.frame(y = c(d$y, rep(mean(d$y), nrow(miss))))
  for (t in terms) dd[[t]] <- factor(c(as.character(d[[t]]), miss[[t]]), levels = levels(d[[t]]))
  idx <- nrow(d) + seq_len(nrow(miss)); form <- ps_block_formula(kind)
  for (it in 1:500) {
    new <- stats::fitted(stats::lm(form, data = dd))[idx]
    done <- max(abs(new - dd$y[idx])) < 1e-12
    dd$y[idx] <- new
    if (done) break
  }
  lines <- character(0)
  if (nrow(miss) == 1) {
    obs <- d; tot <- sum(obs$y)
    if (kind == "rcbd") {
      a <- nlevels(d$treatment); b <- nlevels(d$block)
      yi <- sum(obs$y[obs$treatment == miss$treatment]); yj <- sum(obs$y[obs$block == miss$block])
      lines <- c(sprintf("Missing value for %s %s in %s %s. Totals without it: y'ᵢ. = %s, y'.ⱼ = %s, y'.. = %s.",
                         ps_lab_plain("treatment", st), miss$treatment, ps_lab_plain("block", st), miss$block, ps_fmt(yi, 7), ps_fmt(yj, 7), ps_fmt(tot, 7)),
                 sprintf("x = (a y'ᵢ. + b y'.ⱼ − y'..) / ((a − 1)(b − 1)) = (%d × %s + %d × %s − %s) / (%d × %d) = %s",
                         a, ps_fmt(yi, 7), b, ps_fmt(yj, 7), ps_fmt(tot, 7), a - 1, b - 1, ps_fmt(dd$y[idx], 6)))
    } else if (kind == "latin") {
      p <- nlevels(d$treatment)
      yr <- sum(obs$y[obs$row == miss$row]); yt <- sum(obs$y[obs$treatment == miss$treatment]); yc <- sum(obs$y[obs$column == miss$column])
      lines <- c(sprintf("Missing value in row %s, column %s (treatment %s). Totals without it: y'ᵢ.. = %s, y'.ⱼ. = %s, y'..ₖ = %s, y'... = %s.",
                         miss$row, miss$column, miss$treatment, ps_fmt(yr, 7), ps_fmt(yt, 7), ps_fmt(yc, 7), ps_fmt(tot, 7)),
                 sprintf("x = [p(y'ᵢ.. + y'.ⱼ. + y'..ₖ) − 2y'...] / ((p − 2)(p − 1)) = [%d × (%s + %s + %s) − 2 × %s] / (%d × %d) = %s",
                         p, ps_fmt(yr, 7), ps_fmt(yt, 7), ps_fmt(yc, 7), ps_fmt(tot, 7), p - 2, p - 1, ps_fmt(dd$y[idx], 6)))
    }
  }
  est <- miss[, terms, drop = FALSE]; est$Estimate <- dd$y[idx]
  list(d = dd, est = est, n = nrow(miss), lines = lines)
}
ps_lab_plain <- function(key, st) st$roles[[key]] %||% key
ps_missing_txt <- function(miss, meta) paste(vapply(seq_len(nrow(miss)), function(i)
  paste(sprintf("%s %s", vapply(names(miss), function(k) ps_lab(meta, k), ""), unlist(miss[i, ])), collapse = ", "), ""), collapse = "; ")

ps_block_anova <- function(kind, fit, d, nmiss = 0) {
  a <- stats::anova(fit); terms <- ps_block_terms(kind)
  sse <- a["Residuals", "Sum Sq"]; dfe <- a["Residuals", "Df"] - nmiss; mse <- sse / dfe
  tab <- do.call(rbind, lapply(terms, function(t) {
    ss <- a[t, "Sum Sq"]; df <- a[t, "Df"]; ms <- ss / df; f <- ms / mse
    data.frame(term = t, df = df, ss = ss, ms = ms, F = f, p = stats::pf(f, df, dfe, lower.tail = FALSE), stringsAsFactors = FALSE)
  }))
  tab <- tab[order(tab$term != "treatment"), , drop = FALSE]; rownames(tab) <- NULL
  list(table = tab, sse = sse, dfe = dfe, mse = mse, sst = sum((d$y - mean(d$y))^2), dft = nrow(d) - 1 - nmiss)
}

ps_block_anova_df <- function(res) {
  an <- res$an; tab <- an$table
  data.frame(Source = c(unname(res$term_labels[tab$term]), "Error", "Total"), df = c(tab$df, an$dfe, an$dft),
             `Sum of squares` = ps_fmt(c(tab$ss, an$sse, an$sst), 6), `Mean square` = c(ps_fmt(tab$ms, 6), ps_fmt(an$mse, 6), ""),
             F0 = c(ps_fmt(tab$F, 5), "", ""), `P-value` = c(ps_p(tab$p), "", ""), check.names = FALSE)
}

# How the sums of squares are worked out, with the numbers.
ps_block_formula_lines <- function(kind, d, an, fill = NULL) {
  f <- function(x, k = 7) ps_fmt(x, k); N <- nrow(d); tot <- sum(d$y); cf <- tot^2 / N
  tab <- an$table; row <- function(t) tab[tab$term == t, ]
  tl <- function(t) sprintf("%s = %s on %d df", ps_ss_name(t), f(row(t)$ss), row(t)$df)
  head <- c(sprintf("N = %d,   y.. = %s,   ȳ.. = %s%s", N, f(tot), f(tot / N, 6), if (!is.null(fill)) " (with the estimated value)" else ""),
            sprintf("SS_T = Σ y² − y..²/N = %s − %s = %s", f(sum(d$y^2), 8), f(cf, 8), f(an$sst)))
  body <- switch(kind,
    rcbd = c(sprintf("SS_Treatments = Σ yᵢ.²/b − y..²/N = %s on a − 1 = %d df", f(row("treatment")$ss), row("treatment")$df),
             sprintf("SS_Blocks = Σ y.ⱼ²/a − y..²/N = %s on b − 1 = %d df", f(row("block")$ss), row("block")$df)),
    latin = c(sprintf("SS_Treatments = Σ y.ⱼ.²/p − y...²/N = %s on p − 1 = %d df", f(row("treatment")$ss), row("treatment")$df),
              sprintf("SS_Rows = Σ yᵢ..²/p − y...²/N = %s,   SS_Columns = Σ y..ₖ²/p − y...²/N = %s (each on %d df)", f(row("row")$ss), f(row("column")$ss), row("row")$df)),
    glsd = c(sprintf("SS_Latin letters (treatments) = %s,   SS_Greek letters = %s", f(row("treatment")$ss), f(row("greek")$ss)),
             sprintf("SS_Rows = %s,   SS_Columns = %s (each sum of squares: Σ total²/p − y....²/N, on p − 1 = %d df)", f(row("row")$ss), f(row("column")$ss), row("row")$df)))
  tr <- row("treatment")
  c(head, body,
    sprintf("SS_E = SS_T − (the other sums of squares) = %s on %d df%s", f(an$sse), an$dfe, if (!is.null(fill)) sprintf(" (%d lost to the estimated value)", fill$n) else ""),
    sprintf("F0 = MS_Treatments / MS_E = %s / %s = %s,   df = (%d, %d)", f(tr$ms, 6), f(an$mse, 6), f(tr$F, 5), tr$df, an$dfe))
}

# ---------- Information available (step 4) for blocked designs ----------

ps_info_block <- function(kind, st, meta, s) {
  d <- st$d; lv <- levels(d$treatment); a <- length(lv); nm <- function(k) ucfirst(ps_lab(meta, k))
  lvl <- function(k) sprintf("%s: %d levels (%s)", nm(k), nlevels(d[[k]]), ps_list(levels(d[[k]]), 8))
  miss <- st$missing; nmiss <- if (is.null(miss)) 0 else nrow(miss)
  design <- switch(kind,
    rcbd = sprintf("Randomized complete block design: every %s appears once in each of the %d %s.", ps_lab(meta, "treatment"), nlevels(d$block), pl_word(ps_lab(meta, "block"))),
    latin = sprintf("%d × %d Latin square: each %s appears once in every row (%s) and every column (%s).", a, a, ps_lab(meta, "treatment"), ps_lab(meta, "row"), ps_lab(meta, "column")),
    glsd = sprintf("%d × %d Graeco-Latin square: Latin letters (%s) and Greek letters (%s) each appear once in every row and column, and every Latin letter meets every Greek letter once.",
                   a, a, ps_lab(meta, "treatment"), ps_lab(meta, "greek")))
  blocks <- switch(kind, rcbd = lvl("block"), latin = paste(lvl("row"), lvl("column"), sep = "; "),
                   glsd = paste(lvl("row"), lvl("column"), sep = "; "))
  model <- switch(kind, rcbd = "yᵢⱼ = μ + τᵢ + βⱼ + εᵢⱼ (treatment i, block j)",
                  latin = "yᵢⱼₖ = μ + αᵢ + τⱼ + βₖ + εᵢⱼₖ (row i, treatment j, column k)", glsd = "yᵢⱼₖₗ = μ + θᵢ + τⱼ + ωₖ + Ψₗ + εᵢⱼₖₗ (row, Latin letter, Greek letter, column)")
  facts <- data.frame(What = c("Design", "Response", if (kind == "glsd") "Latin letters (treatments)" else "Treatments", if (kind == "glsd") "Greek letters" else NULL,
                               if (kind %in% c("latin", "glsd")) "Blocking factors (rows and columns)" else "Blocks", "Observations", "Model", "Population distribution"),
    Information = c(design,
                    sprintf("%s (%s%s)", st$roles$response, ps_lab(meta, "response"), if (nzchar(meta$labels$unit %||% "")) paste0(", ", meta$labels$unit) else ""),
                    lvl("treatment"), if (kind == "glsd") lvl("greek") else NULL, blocks,
                    if (nmiss) sprintf("%d observed; %s missing (%s), estimated in step 5.", st$n, plural(nmiss, "value"), ps_missing_txt(miss, meta))
                    else sprintf("%d (one in every cell)", st$n),
                    model,
                    "Not stated. Normality, constant variance (Breusch-Pagan) and independence of the residuals are checked after the test (assumption checks)."),
    stringsAsFactors = FALSE)
  if (isTRUE(meta$random_blocks)) facts <- rbind(facts, data.frame(What = "Blocks are", Information = "Random: a sample from a larger population of blocks, so the block variance component is estimated.", stringsAsFactors = FALSE))
  list(facts = facts, normality = NULL, independence = NULL, equal_var = NULL, stated = FALSE, family_auto = "param", family = "param",
       family_reason = sprintf("The parametric test (%s) is always run first. If an assumption check fails afterwards, the %s is used.", ps_param_name(kind), ps_np_name(kind)),
       suggest = "anova", suggest_reason = sprintf("The blocking factors are removed from the error, so the treatments are compared with the %s.", ps_param_name(kind)),
       sigma_known = FALSE)
}

# ---------- Tests (step 5 and the non-parametric restart) ----------

# The permutation test of the lecture's Quade procedure (coin::oneway_test with 10,000 resamples on the ranked residuals): the Kruskal-Wallis
# statistic H of the ranks is recomputed for B random re-assignments of the ranks to the treatments. p = (1 + #{H* >= H}) / (B + 1), and the
# critical value is the (1 - alpha) quantile of the permutation distribution, so the p-value and the rejection region always agree.
PS_PERM_B <- 10000L
ps_perm_kw <- function(rr, g, alpha = 0.05, B = PS_PERM_B, seed = 1) {
  g <- droplevels(as.factor(g)); gi <- as.integer(g); k <- nlevels(g); n <- tabulate(gi, k); N <- length(rr)
  ties <- table(rr); cf <- 1 - sum(ties^3 - ties) / (N^3 - N)
  Hf <- function(x) (12 / (N * (N + 1)) * sum(rowsum(x, gi)^2 / n) - 3 * (N + 1)) / cf
  obs <- Hf(rr); old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv())
  set.seed(seed); H <- vapply(seq_len(B), function(b) Hf(rr[sample.int(N)]), 0)
  if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
  list(stat = obs, null = H, p = (1 + sum(H >= obs - 1e-9)) / (B + 1), crit = unname(stats::quantile(H, 1 - alpha, type = 1)), B = B)
}

# Wilcoxon rank-sum test for every pair of treatments, Bonferroni adjusted (used after Quade's test).
ps_wilcox_pairs <- function(rr, g, alpha) {
  w <- pairwise_wilcox(rr, g, FALSE, "bonferroni")
  m <- tapply(rr, droplevels(as.factor(g)), mean)
  w$diff <- unname(m[w$j] - m[w$i]); w$stat <- NA_real_; w$signif <- !is.na(w$p) & w$p < alpha
  w
}

ps_run_block <- function(kind, test, st, meta, s) {
  a <- s$alpha; conf <- 1 - a; d <- st$d; lv <- levels(d$treatment)
  out <- list(kind = kind, test = test, settings = s, alpha = a, conf = conf, alt = "greater", ref = NA, levels = lv, control = meta$control,
              term_labels = vapply(stats::setNames(ps_block_terms(kind), ps_block_terms(kind)), function(t) ps_term_label(kind, t, meta), ""))
  if (test == "anova") {
    fill <- ps_fill_missing(kind, st)
    dd <- if (!is.null(fill)) fill$d else d
    fit <- stats::aov(ps_block_formula(kind), data = dd)
    an <- ps_block_anova(kind, fit, dd, if (!is.null(fill)) fill$n else 0)
    tr <- an$table[an$table$term == "treatment", ]
    t <- mk_test("anova", ps_param_name(kind), "param", "F", tr$F, tr$p, "Partial η²", tr$ss / (tr$ss + an$sse),
                 df = sprintf("%d, %d", tr$df, an$dfe), dist = "F", about = "Treatments compared after removing the blocking factors.")
    t$df1 <- tr$df; t$df2 <- an$dfe
    ph <- posthoc_all(fit, dd, "treatment", an$mse, an$dfe, a, conf, control = meta$control, dunnett = FALSE)
    out <- c(out, list(t = t, fit = fit, d = dd, an = an, ph_all = ph, ci_tab = ph$methods$tukey, ci_name = "Tukey", fill = fill,
                       formula = c(if (!is.null(fill)) fill$lines, ps_block_formula_lines(kind, dd, an, fill))))
    out$anova_df <- ps_block_anova_df(out)
    if (!is.null(fill) && kind == "rcbd") {
      ex <- stats::anova(stats::lm(y ~ block + treatment, data = d))
      out$exact <- data.frame(Analysis = c("Estimated missing value (approximate)", "Exact (general regression significance test)"),
                              `SS_Treatments` = ps_fmt(c(tr$ss, ex["treatment", "Sum Sq"]), 6), df = c(sprintf("%d, %d", tr$df, an$dfe), sprintf("%d, %d", ex["treatment", "Df"], ex["Residuals", "Df"])),
                              F0 = ps_fmt(c(tr$F, ex["treatment", "F value"]), 5), `P-value` = ps_p(c(tr$p, ex["treatment", "Pr(>F)"])), check.names = FALSE)
    }
    if (isTRUE(meta$random_blocks)) {
      msb <- an$table$ms[an$table$term == "block"]; nb <- nlevels(dd$treatment)
      out$varcomp <- list(msb = msb, mse = an$mse, a = nb, value = max(0, (msb - an$mse) / nb), raw = (msb - an$mse) / nb)
    }
  } else if (test == "friedman") {
    m <- stats::aggregate(y ~ treatment + block, data = d, FUN = mean)
    full <- names(which(table(m$block) == nlevels(d$treatment))); dropped <- setdiff(levels(d$block), full)
    m <- m[m$block %in% full, ]; m$block <- droplevels(m$block); m$treatment <- droplevels(m$treatment)
    b <- nlevels(m$block); k <- nlevels(m$treatment)
    fr <- stats::friedman.test(y ~ treatment | block, data = m)
    R <- stats::ave(m$y, m$block, FUN = rank); Ri <- tapply(R, m$treatment, sum); chi0 <- 12 / (b * k * (k + 1)) * sum(Ri^2) - 3 * b * (k + 1)
    t <- mk_test("friedman", "Friedman test", "nonpar", "χ²r", fr$statistic, fr$p.value, "Kendall's W", unname(fr$statistic) / (b * (k - 1)),
                 df = k - 1, dist = "chisq", about = "Ranks the responses within each block.")
    t$df1 <- k - 1
    nem <- nemenyi_friedman(m$y, m$treatment, m$block); nem$signif <- nem$p < a
    # Wilcoxon signed-rank test on every pair of treatments across the blocks (paired), Bonferroni adjusted (lecture slides 299 and 314)
    mo <- m[order(m$treatment, m$block), ]
    wsr <- pairwise_wilcox(mo$y, mo$treatment, TRUE, "bonferroni"); cen <- stats::setNames(as.numeric(tapply(R, m$treatment, mean)), levels(m$treatment))
    wsr$diff <- unname(cen[wsr$j] - cen[wsr$i]); wsr$stat <- NA_real_; wsr$signif <- !is.na(wsr$p) & wsr$p < a
    out <- c(out, list(t = t, d = m, centre = cen, np_ph = nem, np_ph_w = wsr,
                       formula = c(if (length(dropped)) sprintf("Blocks with a missing value are left out (%s), as the Friedman test needs every treatment in every block.", paste(dropped, collapse = ", ")),
                                   sprintf("Rank the %d treatments within each of the b = %d blocks, then add the ranks of each treatment: %s", k, b,
                                           paste(sprintf("R(%s) = %s", names(Ri), ps_fmt(Ri, 5)), collapse = ",  ")),
                                   sprintf("χ²r = 12 / (b k (k + 1)) × Σ Rᵢ² − 3b(k + 1) = %s", ps_fmt(chi0, 5)),
                                   if (abs(chi0 - unname(fr$statistic)) > 1e-8) sprintf("Corrected for ties within blocks: χ²r = %s", ps_fmt(unname(fr$statistic), 5)),
                                   sprintf("df = k − 1 = %d;   χ²r is compared with the χ² distribution", k - 1)),
                       rank_table = data.frame(Treatment = levels(m$treatment), Median = ps_fmt(tapply(m$y, m$treatment, stats::median)),
                                               `Rank sum` = ps_fmt(Ri, 6), `Mean rank` = ps_fmt(Ri / b, 4), check.names = FALSE),
                       rank_title = "Ranks within blocks"))
  } else if (test == "quade") {
    bl <- ps_nuisance(kind)
    bm <- stats::lm(stats::as.formula(paste("y ~", paste(bl, collapse = " + "))), data = d)
    rr <- rank(stats::residuals(bm)); g <- d$treatment
    kw <- stats::kruskal.test(rr ~ g); k <- nlevels(g)
    pm <- ps_perm_kw(rr, g, a)
    t <- mk_test("quade", "Quade's test", "nonpar", "H", kw$statistic, pm$p, NULL, NA, df = k - 1, dist = "perm",
                 about = "Removes the blocking factors, ranks the residuals and compares the treatments with a permutation test.")
    t$df1 <- k - 1
    dn <- dunn_test(rr, g, "holm"); dn$signif <- dn$p < a
    wr <- ps_wilcox_pairs(rr, g, a)
    out <- c(out, list(t = t, d = d, centre = stats::setNames(as.numeric(tapply(rr, g, mean)), levels(g)), np_ph = dn, np_ph_w = wr, perm_p = pm$p, chisq_p = kw$p.value, perm_dist = pm$null, perm_crit = pm$crit,
                       formula = c(sprintf("Quade's test: fit the blocking factors only (y ~ %s) and rank the N = %d residuals.", paste(vapply(bl, function(x) ps_lab(meta, x), ""), collapse = " + "), length(rr)),
                                   sprintf("H = 12 / (N(N + 1)) × Σ Rᵢ²/nᵢ − 3(N + 1) on the ranked residuals = %s,   df = k − 1 = %d", ps_fmt(unname(kw$statistic), 5), k - 1),
                                   sprintf("Permutation test (as in the lecture): the ranks are shuffled among the treatments %s times and H is recomputed each time; p = (1 + number of H* ≥ H) / (B + 1) = %s, critical value (the %g%% point of the permutation distribution) = %s.",
                                           format(pm$B, big.mark = ","), ps_p(pm$p), 100 * (1 - a), ps_fmt(pm$crit, 4)),
                                   sprintf("For comparison, the χ² approximation with k − 1 = %d df gives p = %s.", k - 1, ps_p(kw$p.value))),
                       rank_table = data.frame(Treatment = levels(g), Median = ps_fmt(tapply(d$y, g, stats::median)),
                                               `Mean rank of the residuals` = ps_fmt(tapply(rr, g, mean), 4), check.names = FALSE),
                       rank_title = "Ranks of the residuals by treatment"))
  } else stop(sprintf("The test '%s' is not available for this design.", test))
  t <- out$t
  out$dist <- t$dist; out$df1 <- t$df1 %||% NA; out$df2 <- t$df2 %||% NA
  out$p <- t$p; out$reject <- !is.na(t$p) && t$p < a
  out
}

# ---------- Displays ----------

# Treatment means against a t distribution scaled by √(MSE/n) (Montgomery, Section 3.5.3).
ps_plot_scaled_t <- function(res) {
  ph <- res$ph_all; mse <- (res$an %||% res$anova)$mse; dfe <- (res$an %||% res$anova)$dfe
  n <- length(res$d$y %||% res$r$data$y) / length(res$levels)
  s <- sqrt(mse / n); m <- stats::setNames(ph$means$mean, ph$means$level); ctr <- mean(m)
  x <- seq(min(m, ctr - 4 * s) - s, max(m, ctr + 4 * s) + s, length.out = 400)
  dens <- data.frame(x = x, y = stats::dt((x - ctr) / s, dfe) / s)
  pts <- data.frame(x = m, lab = names(m))
  ggplot(dens, aes(x, y)) + geom_area(fill = GREEN, alpha = .12) + geom_line(colour = GREEN, linewidth = 1) +
    geom_point(data = pts, aes(x, 0), colour = PETROL, size = 3.4, inherit.aes = FALSE) +
    geom_text(data = pts, aes(x, 0, label = lab), vjust = -1.2, colour = INK, size = 3.4, inherit.aes = FALSE) +
    labs(x = sprintf("Treatment means (scale √(MSE/n) = %s)", ps_fmt(s, 4)), y = NULL) + theme_sds() +
    theme(axis.text.y = element_blank())
}
