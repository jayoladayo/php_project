# Problem Sets, Chapter 5: factorial designs (two or three factors), run in a completely
# randomized layout, in blocks (RCBD), or in a Latin or Graeco-Latin square.
# Follows the lecturer's Topic 6 notes:
#   ANOVA          main effects A, B (C) and the interactions, each with its F test
#   post-hoc       main effects: Fisher LSD, Tukey, Bonferroni, Scheffé (Dunnett against a control);
#                  interactions: simple effects (levels of one factor within each level of the other)
#   assumptions    normality, constant variance and independence of the residuals
#   if one fails   CRD: Kruskal-Wallis for A, B and A×B, then Dunn
#                  RCBD: Friedman (ranks within blocks), then Nemenyi or Wilcoxon signed-rank
#                  Latin and Graeco-Latin squares: Quade (rank the residuals), then Dunn or Wilcoxon
# Plain R with no Shiny, so it can be tested on its own.

PS_FACT_ROLES <- PS_FACT_KEYS

ps_fact_nuis <- function(kind) switch(kind, fact = , split = character(0), factb = , factc = "block", factl = c("row", "column"), factg = c("row", "column", "greek"))

# Right-hand side of the factorial model. One observation per combination: with two factors only the
# main effects (the interaction is Tukey's one-df test); with three or more the main effects and the
# two-factor interactions, and the higher-order interactions form the error (the usual 2^k practice).
ps_fact_rhs <- function(st) {
  f <- st$ffacs
  if (isTRUE(st$unrep)) paste(f, collapse = " + ")
  else if (isTRUE(st$cpool)) {   # the tested effects, as -1/+1 columns. All the main-effect columns are named first (and the untested ones removed), so that R keeps the order of the letters inside every interaction term.
    tt <- vapply(ps_fact_effects(st, NULL), function(e) e$term, ""); mains <- paste0(".", LETTERS[seq_along(f)]); drop <- setdiff(mains, tt)
    paste(paste(c(mains, setdiff(tt, mains)), collapse = " + "), if (length(drop)) paste("-", drop, collapse = " ") else "")
  }
  else if (isTRUE(st$pool)) sprintf("(%s)^2", paste(f, collapse = " + "))
  else paste(f, collapse = " * ")
}
ps_fact_formula <- function(kind, st) stats::as.formula(paste("y ~", paste(c(ps_fact_nuis(kind), ps_fact_rhs(st)), collapse = " + ")))

# Which factorial layout the data form, or NA when it cannot be analysed.
ps_fact_kind <- function(st) {
  if (isTRUE(st$split)) return(ps_split_kind(st))
  d <- st$d; f <- st$ffacs; has <- function(k) k %in% st$facs
  if (any(vapply(f, function(r) nlevels(d[[r]]) < 2, TRUE))) return(NA_character_)
  if (any(table(d[f]) == 0)) return(NA_character_)
  extra <- intersect(c("block", "row", "column", "greek"), st$facs)
  kind <- if (has("row") && has("column")) { if (has("greek")) "factg" else "factl" }
          else if (!length(extra)) "fact" else if (identical(extra, "block")) { if (isTRUE(st$conf)) "factc" else "factb" } else return(NA_character_)
  X <- tryCatch(stats::model.matrix(ps_fact_formula(kind, st), data = d), error = function(e) NULL)
  if (is.null(X) || nrow(d) - qr(X)$rank < 1) return(NA_character_)
  kind
}

# Every effect of the design, in textbook order: A, B, (C), AB, (AC, BC, ABC, ...). `meta` may be NULL (labels are then the codes).
ps_fact_effects_all <- function(st, meta) {
  f <- st$ffacs; codes <- LETTERS[seq_along(f)]
  ix <- unlist(lapply(seq_along(f), function(k) utils::combn(seq_along(f), k, simplify = FALSE)), recursive = FALSE)
  out <- lapply(ix, function(i) list(code = paste(codes[i], collapse = ""), roles = f[i],
                                     term = if (isTRUE(st$cpool)) paste0(".", codes[i], collapse = ":") else paste(f[i], collapse = ":"),
                                     label = if (is.null(meta)) paste(codes[i], collapse = "") else paste(vapply(f[i], function(r) ucfirst(ps_lab(meta, r)), ""), collapse = " × "), main = length(i) == 1))
  if (isTRUE(st$split)) out <- lapply(out, function(e) { e$stratum <- ps_split_stratum_of(st, e$roles); e })
  if (!is.null(st$frac)) out <- lapply(out, function(e) { e$label <- ps_frac_label(st, e$code); e$code <- unname(st$frac$leader[e$code]); e })   # each effect stands for a set of aliases
  if (isTRUE(st$conf)) out <- out[!vapply(out, function(e) e$code %in% st$conf_codes, TRUE)]       # confounded with the blocks: cannot be estimated
  stats::setNames(out, vapply(out, `[[`, "", "code"))
}
# The effects that are tested. A 2^k design with one observation per combination tests the effects that are not
# put into the error (st$pool_codes: chosen by the student in step 4, the plots' suggestion by default); a design
# with factors of more than two levels pools the interactions of three or more factors.
ps_fact_effects <- function(st, meta) {
  ef <- ps_fact_effects_all(st, meta)
  if (isTRUE(st$cpool)) ef <- ef[setdiff(names(ef), st$pool_codes)]
  else if (isTRUE(st$pool)) ef <- ef[vapply(ef, function(e) length(e$roles) <= 2, TRUE)]
  ef
}

# ---- which effects go into the error (one observation per combination, two levels per factor) ----
# the codes of the effects of a 2^k design, in textbook order
ps_fact_codes <- function(k) { codes <- LETTERS[seq_len(k)]; vapply(unlist(lapply(seq_len(k), function(j) utils::combn(codes, j, simplify = FALSE)), recursive = FALSE), paste, "", collapse = "") }
# the fixed rule: the interactions of three or more factors
ps_fact_pool_rule <- function(st) { if (isTRUE(st$split)) return(ps_split_pool_rule(st)); cd <- ps_fact_codes_st(st); union(st$conf_codes, cd[nchar(cd) >= 3]) }
# the suggestion read from the plot: the effects that sit with the small ones (Lenth's margin of error)
ps_fact_pool_suggest <- function(st) {
  if (isTRUE(st$split)) return(ps_split_pool_suggest(st))
  ce <- ps_fact_contrasts(st, NULL); len <- ps_lenth(ce$effect)
  p <- ce$code[abs(ce$effect) <= len$me]
  if (length(p) < 1 || length(p) >= nrow(ce)) p <- setdiff(ps_fact_pool_rule(st), st$conf_codes)
  if (length(p) < 1 || length(p) >= nrow(ce)) p <- ce$code[which.min(abs(ce$effect))]
  union(st$conf_codes, p)   # the confounded effects are never tested
}
# the student's choice (settings s$pool_sel) replaces the suggestion; at least one effect must stay in the error and one be tested
ps_fact_set_pool <- function(st, s) {
  if (isTRUE(st$split) && isTRUE(st$cpool)) return(ps_split_set_pool(st, s))
  if (isTRUE(st$cpool)) {
    sel0 <- intersect(as.character(unlist(s[["pool_sel"]])), ps_fact_codes_st(st)); sel <- union(st$conf_codes, sel0)
    if (length(sel0) >= 1 && length(sel) >= 1 && length(sel) < 2^length(st$ffacs) - 1) st$pool_codes <- sel
  }
  st
}
# "A + BCD" (an alias set of a fraction) is its own name; any other effect is shown as "label (code)"
ps_effname <- function(label, code) ifelse(grepl("^[A-Z]+( [+−] [A-Z]+)*$", label), label, sprintf("%s (%s)", label, code))
ps_fact_unrep_codes <- function(ef) names(ef)[vapply(ef, function(e) e$main, TRUE)]
ps_fact_flabs <- function(st, meta) vapply(stats::setNames(st$ffacs, st$ffacs), function(r) ucfirst(ps_lab(meta, r)), "")

# ---------- Hypotheses (step 2 and step 9) ----------

ps_fact_hypotheses <- function(st, meta, family = "param") {
  d <- st$d; resp <- ps_lab(meta, "response"); np <- identical(family, "nonpar")
  centre <- if (np) "median" else "mean"; ef <- ps_fact_effects_all(st, meta)   # every effect is stated; the ones put into the error are not tested
  greek <- c("α", "β", "γ", "δ", "ζ"); idxl <- c("i", "j", "k", "l", "m")
  lc <- function(r) tolower(ps_lab(meta, r))
  if (!is.null(st$frac)) return(lapply(ef, function(e) { lead <- strsplit(e$label, " ")[[1]][1]; aliased <- grepl(" ", e$label)
    list(h0 = sprintf("The effect %s is zero: it does not change the %s %s%s.", e$label, centre, resp, if (aliased) sprintf(" (the aliased effects cannot be told apart, so a significant result is read as the lowest-order effect, %s)", lead) else ""),
         h1 = sprintf("The effect %s is not zero: it changes the %s %s.", e$label, centre, resp),
         h0s = if (np) sprintf("H0: effect %s = 0 (same median at both levels)", lead) else sprintf("H0: [%s] = 0", lead),
         h1s = if (np) sprintf("H1: effect %s ≠ 0", lead) else sprintf("H1: [%s] ≠ 0", lead)) }))
  out <- lapply(ef, function(e) {
    ix <- match(e$roles, st$ffacs)
    if (e$main) {
      L <- nlevels(d[[e$roles]]); lab <- lc(e$roles)
      sym <- if (np) "η" else greek[ix]
      lev <- if (L <= 4) paste(sprintf("%s%d", sym, seq_len(L)), collapse = " = ") else sprintf("%s1 = … = %s%d", sym, sym, L)
      list(h0 = sprintf("%s has no effect: the %s %s is the same at every level of %s (%s).", ucfirst(lab), centre, resp, lab, ps_list(levels(d[[e$roles]]), 5)),
           h1 = sprintf("%s affects the %s %s: at least one level of %s gives a different %s.", ucfirst(lab), centre, resp, lab, centre),
           h0s = if (np) sprintf("H0: %s", lev) else sprintf("H0: %s = 0", lev),
           h1s = if (np) sprintf("H1: ηᵢ ≠ ηⱼ for at least one pair") else sprintf("H1: %sᵢ ≠ 0 for at least one level", greek[ix]))
    } else {
      labs <- vapply(e$roles, lc, ""); two <- length(labs) == 2; nl <- length(labs)
      sym <- paste0("(", paste(greek[ix], collapse = ""), ")", paste(idxl[seq_along(ix)], collapse = ""))
      lastl <- labs[nl]; init <- paste(labs[-nl], collapse = " × ")
      list(h0 = if (two) sprintf("There is no interaction between %s and %s: the effect of %s on the %s %s is the same at every level of %s.", labs[1], labs[2], labs[1], centre, resp, labs[2])
                else sprintf("There is no %s interaction: the %s interaction on the %s %s is the same at every level of %s.", paste(labs, collapse = " × "), init, centre, resp, lastl),
           h1 = if (two) sprintf("%s and %s interact: the effect of %s on the %s %s depends on the level of %s.", ucfirst(labs[1]), labs[2], labs[1], centre, resp, labs[2])
                else sprintf("The %s interaction is present: the %s interaction on the %s %s depends on the level of %s.", paste(labs, collapse = " × "), init, centre, resp, lastl),
           h0s = if (np) sprintf("H0: no %s interaction", paste(e$code)) else sprintf("H0: %s = 0 for all levels", sym),
           h1s = if (np) sprintf("H1: %s interaction", paste(e$code)) else sprintf("H1: %s ≠ 0 for at least one combination", sym))
    }
  })
  if (isTRUE(st$unrep)) out <- out[ps_fact_unrep_codes(ef)]
  out
}

# ---------- Information available (step 4) ----------

ps_fact_model_text <- function(kind, st) {
  n <- length(st$ffacs)
  mainsum <- paste(c("αᵢ", "βⱼ", "γₖ", "δₗ", "ζₘ")[seq_len(n)], collapse = " + ")
  core <- if (!is.null(st$frac)) "y = μ + (one term for each set of aliased effects: the lowest-order effect stands for the set) + ε"
          else if (isTRUE(st$unrep)) "yᵢⱼ = μ + αᵢ + βⱼ + εᵢⱼ (no interaction term: one observation per combination)"
          else if (isTRUE(st$pool)) sprintf("y = μ + %s + (interactions) + ε: one observation per combination, so the effects put into the error (chosen below) form ε", mainsum)
          else if (n == 2) "yᵢⱼₖ = μ + αᵢ + βⱼ + (αβ)ᵢⱼ + εᵢⱼₖ"
          else if (n == 3) "yᵢⱼₖₗ = μ + αᵢ + βⱼ + γₖ + (αβ)ᵢⱼ + (αγ)ᵢₖ + (βγ)ⱼₖ + (αβγ)ᵢⱼₖ + εᵢⱼₖₗ"
          else sprintf("y = μ + %s + all the interactions (two-factor up to the %d-factor interaction) + ε", mainsum, n)
  switch(kind, fact = core, factb = , factc = paste(core, "plus a block effect"), factl = paste(core, "plus row and column effects"),
         factg = paste(core, "plus row, column and Greek-letter effects"),
         split = if (isTRUE(st$cpool)) core else if (isTRUE(st$split_nested)) "yᵢⱼₖ = μ + αᵢ (whole-plot factor) + Wₖ₍ᵢ₎ (whole plot within αᵢ: the whole-plot error) + βⱼ (subplot factor) + (αβ)ᵢⱼ + εᵢⱼₖ (subplot error)"
                 else "yᵢⱼₖ = μ + τᵢ (block) + αⱼ (whole-plot factor) + (τα)ᵢⱼ (whole-plot error) + βₖ (subplot factor) + (αβ)ⱼₖ + εᵢⱼₖ (subplot error)")
}

ps_info_fact <- function(kind, st, meta, s) {
  d <- st$d; f <- st$ffacs; nf <- length(f); lv <- vapply(f, function(r) nlevels(d[[r]]), 0L)
  ncell <- prod(lv); r <- unique(st$cellreps); nested <- isTRUE(st$split_nested)
  flab <- function(r) ucfirst(ps_lab(meta, r))
  design <- switch(kind,
    fact = if (!is.null(st$frac)) sprintf("Fractional factorial design %s in a completely randomized layout: %d of the %d runs of the full 2^%d design were made (a 1/%d fraction), so every estimate stands for a set of aliased effects.",
                                          ps_frac_name(st), st$frac$runs, 2^st$frac$k, st$frac$k, 2^st$frac$p)
           else sprintf("Factorial design in a completely randomized layout: the %d factors are crossed, so every combination of their levels is a treatment%s.", nf,
                   if (all(lv == 2)) sprintf(" (a 2^%d design: every factor has a low and a high level)", nf) else ""),
    factb = sprintf("Factorial design in %d blocks (RCBD): every combination of the factor levels appears once in each block.", nlevels(d$block)),
    factc = sprintf("Confounded 2^%d design: %d blocks too small for every run, so %s confounded with the blocks (it cannot be estimated separately and is left out of the model).", nf, nlevels(d$block),
                    if (length(st$conf_codes)) paste(c("the effect", "the effects")[(length(st$conf_codes) > 1) + 1], paste(st$conf_codes, collapse = ", "), c("is", "are")[(length(st$conf_codes) > 1) + 1]) else "some effects are confounded with the blocks in some replicates only (partial confounding), so they are estimated from the other replicates, and no effect is"),
    factl = sprintf("Factorial design in a Latin square: the %d factors are crossed and the treatment combinations are placed by row and column.", nf),
    factg = sprintf("Factorial design in a Graeco-Latin square: the %d factors are crossed and the combinations are placed by row, column and Greek letter.", nf),
    split = sprintf("Split-plot design: %d whole-plot %s (hard to change: a level is set once for a whole plot) and %d subplot %s (changed within each whole plot). There are two errors: the whole-plot error and the subplot error.",
                    length(st$wp), if (length(st$wp) == 1) "factor" else "factors", length(st$sp), if (length(st$sp) == 1) "factor" else "factors"))
  fl <- vapply(seq_along(f), function(i) sprintf("%s · %s: %d levels (%s)", LETTERS[i], flab(f[i]), lv[i], ps_list(levels(d[[f[i]]]), 6)), "")
  reps <- if (identical(kind, "split") && nested) sprintf("%d whole plots in all, nested in the %d whole-plot treatments; each whole plot is split into %d subplots, one for each subplot treatment", nlevels(d$block), nlevels(d$.wpc), prod(lv[match(st$sp, f)]))
          else if (identical(kind, "split") && "block" %in% st$facs) sprintf("%d replicates (blocks): in each one every whole-plot treatment is run once, and each whole plot is split into %d subplots", nlevels(d$block), prod(lv[match(st$sp, f)]))
          else if (isTRUE(st$pool)) "1 observation per combination (unreplicated): there is no pure error, so some effects must be put into the error. Choose them below, from the plots."
          else if (isTRUE(st$unrep)) "1 observation per combination: there is no replicate, so the interaction cannot be separated from error."
          else if (kind == "factb") sprintf("%d (one per block)", nlevels(d$block))
          else if (kind == "factc") sprintf("%d runs in %d blocks of %s runs", nrow(d), nlevels(d$block), paste(unique(as.integer(table(d$block))), collapse = " or "))
          else if (length(r) == 1) sprintf("%d per combination (balanced)", r) else sprintf("%d to %d per combination (unbalanced; sequential sums of squares)", min(r), max(r))
  nuis <- intersect(c("block", "row", "column", "greek"), st$facs); nested <- isTRUE(st$split_nested)
  rows <- list(c("Design", design), c("Response", sprintf("%s (%s%s)", st$roles$response, ps_lab(meta, "response"), if (nzchar(meta$labels$unit %||% "")) paste0(", ", meta$labels$unit) else "")),
               c("Factors", paste(fl, collapse = "; ")),
               c("Treatment combinations", sprintf("%s = %d", paste(lv, collapse = " × "), ncell)), c("Replicates", reps))
  if (length(nuis) && nested) rows[[length(rows) + 1]] <- c("Whole plots", sprintf("%s: %d whole plots, each assigned to one whole-plot treatment (%d per treatment)", flab("block"), nlevels(d$block), round(nlevels(d$block) / nlevels(d$.wpc))))
  else if (length(nuis)) rows[[length(rows) + 1]] <- c("Blocking factors", paste(vapply(nuis, function(k) sprintf("%s: %d levels", flab(k), nlevels(d[[k]])), ""), collapse = "; "))
  if (identical(kind, "split")) {
    rows[[length(rows) + 1]] <- c("Whole-plot factors", paste(vapply(st$wp, function(r) sprintf("%s (%s)", flab(r), LETTERS[match(r, f)]), ""), collapse = ", "))
    rows[[length(rows) + 1]] <- c("Subplot factors", paste(vapply(st$sp, function(r) sprintf("%s (%s)", flab(r), LETTERS[match(r, f)]), ""), collapse = ", "))
    rows[[length(rows) + 1]] <- c("Errors", if (nested) "Whole-plot error = whole plots within the whole-plot treatments (tests the whole-plot factors). Subplot error = the within-whole-plot residual (tests the subplot factors and their interactions with the whole-plot factors)."
                                          else if ("block" %in% st$facs) "Whole-plot error = blocks × whole-plot treatments (tests the whole-plot factors). Subplot error = the within-whole-plot residual (tests the subplot factors and their interactions with the whole-plot factors)."
                                          else "No pure error: in each stratum, the effects put into the error (chosen below) form that stratum's error.")
  }
  if (!is.null(st$frac)) { fr <- st$frac
    gl <- function(j) if (j <= 5) flab(PS_FACT_KEYS[j]) else ucfirst(as.character(meta$roles$extra[j - 5]))
    rows[[length(rows) + 1]] <- c("Basic factors", sprintf("%s: a full 2^%d design in these factors", paste(LETTERS[fr$basic], collapse = ", "), fr$m))
    rows[[length(rows) + 1]] <- c(if (fr$p > 1) "Generated factors" else "Generated factor", paste(vapply(fr$gen, function(g) sprintf("%s · %s (%s)", LETTERS[g$j], gl(g$j), sprintf("%s = %s%s", LETTERS[g$j], if (g$sign < 0) "−" else "", ps_word(g$from))), ""), collapse = "; "))
    rows[[length(rows) + 1]] <- c("Generators", paste(ps_frac_gens(st), collapse = ", "))
    rows[[length(rows) + 1]] <- c("Defining relation", ps_frac_defrel(st))
    rows[[length(rows) + 1]] <- c("Resolution", sprintf("%s: %s", ps_frac_roman(fr$resolution), switch(as.character(min(fr$resolution, 5)), `3` = "main effects are aliased with two-factor interactions", `4` = "main effects are clear of two-factor interactions, but two-factor interactions are aliased with each other", "main effects and two-factor interactions are clear of each other")))
    rows[[length(rows) + 1]] <- c("Alias structure", sprintf("%s (aliases of up to three letters are shown; each line is one estimable effect)", paste(fr$set_labels, collapse = ";   ")))
  }
  if (isTRUE(st$conf)) { cb <- vapply(levels(d$block), function(b) paste(ps_conf_combos(st, b), collapse = ", "), "")
    rows[[length(rows) + 1]] <- c("Confounded with blocks", if (length(st$conf_codes)) paste(st$conf_codes, collapse = ", ") else "none completely (partial confounding: an effect is confounded in some replicates only)")
    rows[[length(rows) + 1]] <- c("Runs in each block", paste(sprintf("%s: %s", levels(d$block), cb), collapse = "   |   "))
  }
  rows[[length(rows) + 1]] <- c("Observations", as.character(st$n))
  rows[[length(rows) + 1]] <- c("Model", ps_fact_model_text(kind, st))
  if (isTRUE(meta$random_wp)) rows[[length(rows) + 1]] <- c("Whole-plot factor is", "Random: a sample from a larger population, so a subplot main effect is tested against its interaction with the whole-plot factor.")
  if (isTRUE(meta$random_blocks)) rows[[length(rows) + 1]] <- c("Blocks are", "Random: a sample from a larger population of blocks, so the block variance component is estimated.")
  rows[[length(rows) + 1]] <- c("Population distribution", "Not stated. Normality, constant variance (Breusch-Pagan) and independence of the residuals are checked after the test (assumption checks).")
  facts <- data.frame(What = vapply(rows, `[`, "", 1), Information = vapply(rows, `[`, "", 2), stringsAsFactors = FALSE)
  list(facts = facts, normality = NULL, independence = NULL, equal_var = NULL, stated = FALSE, family_auto = "param", family = "param",
       family_reason = sprintf("The parametric test (%s) is always run first, for the main effect of each factor and for their interaction%s. If an assumption check fails afterwards, the %s is used.",
                               ps_param_name(kind), if (nf > 2) "s" else "", ps_np_name(kind)),
       suggest = "anova", suggest_reason = if (identical(kind, "split")) "Each whole-plot effect is tested against the whole-plot error and each subplot effect against the subplot error." else "Every effect is tested against the error mean square of the factorial model.", sigma_known = FALSE)
}

# ---------- The tests ----------

ps_fact_effects_df <- function(eff, np_stat = NULL, perm = FALSE) {
  stat <- if (is.null(np_stat)) "F0" else np_stat
  out <- data.frame(Effect = ps_effname(eff$label, eff$code), stat = ps_fmt(eff$stat, 5),
                    df = if (is.null(np_stat)) paste0(eff$df, ", ", eff$df2) else as.character(eff$df),
                    crit = ps_fmt(eff$crit, 4), p = ps_p(eff$p), Result = ifelse(eff$p < eff$alpha, "Significant", "Not significant"), stringsAsFactors = FALSE)
  names(out) <- c("Effect", stat, "df", if (is.null(np_stat)) "F critical" else if (perm) "Critical value (permutation)" else "χ² critical", if (perm) "P-value (permutation)" else "P-value", "Result")
  out
}

ps_run_fact <- function(kind, test, st, meta, s) {
  st <- ps_fact_set_pool(st, s)
  a <- s$alpha; d <- st$d; ef <- ps_fact_effects(st, meta)
  out <- list(kind = kind, test = test, settings = s, alpha = a, conf = 1 - a, alt = "greater", ref = NA, levels = levels(d$treatment),
              control = meta$control, ef = ef, ffacs = st$ffacs, d = d, unrep = isTRUE(st$unrep), pool = isTRUE(st$pool), pooled = if (isTRUE(st$cpool)) st$pool_codes, flabs = ps_fact_flabs(st, meta),
              resp = ps_lab(meta, "response"), unit = meta$labels$unit %||% "")
  if (identical(kind, "split")) { out$wp <- st$wp; out$sp <- st$sp; out$random_wp <- isTRUE(meta$random_wp) }
  out <- if (identical(kind, "split")) { if (test == "anova") ps_split_anova(out, kind, st, meta) else ps_split_rank(out, kind, test, st, meta) }
         else if (test == "anova") ps_fact_anova(out, kind, st, meta) else ps_fact_rank(out, kind, test, st, meta)
  eff <- out$effects; best <- eff[which.min(eff$p), ]
  ft <- test %in% c("anova", "splitrank")   # tests that are F tests (the rank-transform ANOVA is an F test on the ranks)
  out$p <- best$p; out$reject <- any(eff$p < a)
  out$dist <- if (ft) "F" else if (identical(test, "quadef")) "perm" else "chisq"; out$df1 <- best$df; out$df2 <- if (ft) best$df2 else NA
  out$summary_msg <- paste0(if (test == "anova") paste0(ps_param_name(kind), ": ") else paste0(ps_np_short(kind), ": "),
                            paste(sprintf("%s %s", eff$code, ps_pe(eff$p)), collapse = ";  "), ".")
  out
}

ps_fact_anova <- function(out, kind, st, meta) {
  a <- out$alpha; conf <- out$conf; d <- st$d; ef <- out$ef; unrep <- out$unrep; nuis <- ps_fact_nuis(kind)
  fit <- stats::aov(ps_fact_formula(kind, st), data = d)
  at <- stats::anova(fit)
  sse <- at["Residuals", "Sum Sq"]; dfe <- at["Residuals", "Df"]; mse <- sse / dfe; sst <- sum((d$y - mean(d$y))^2)
  erow <- function(cd, e, df, df2, ss, ms, f) { if (isTRUE(ss < 1e-12 * sst)) { ss <- 0; ms <- 0; f <- 0 }   # an effect of exactly zero (rounding noise is not shown)
    data.frame(code = cd, term = e$term, label = e$label, main = e$main, df = df, df2 = df2, ss = ss, ms = ms,
                                                       stat = f, p = stats::pf(f, df, df2, lower.tail = FALSE), crit = stats::qf(1 - a, df, df2), alpha = a, stringsAsFactors = FALSE) }
  nonadd <- NULL
  rows <- lapply(names(ef), function(cd) {
    e <- ef[[cd]]
    if (unrep && !e$main) {
      Y <- tapply(d$y, list(d$treatment, d$factorB), sum); rm <- rowMeans(Y); cm <- colMeans(Y); gm <- mean(Y)
      ssn <- sum(outer(rm - gm, cm - gm) * Y)^2 / (sum((rm - gm)^2) * sum((cm - gm)^2)); dfr <- dfe - 1
      nonadd <<- list(ss = ssn, df = 1, rem_ss = sse - ssn, rem_df = dfr, rem_ms = (sse - ssn) / dfr)
      return(erow(cd, e, 1, dfr, ssn, ssn, ssn / ((sse - ssn) / dfr)))
    }
    r <- at[e$term, ]
    erow(cd, e, r[["Df"]], dfe, r[["Sum Sq"]], r[["Mean Sq"]], r[["Mean Sq"]] / mse)
  })
  effects <- do.call(rbind, rows); rownames(effects) <- NULL
  nrows <- do.call(rbind, lapply(nuis, function(t) { r <- at[t, ]; f <- r[["Mean Sq"]] / mse
    data.frame(term = t, label = sprintf("%s (%s)", ucfirst(ps_lab(meta, t)), switch(t, block = "blocks", row = "rows", column = "columns", greek = "Greek letters")),
               df = r[["Df"]], ss = r[["Sum Sq"]], ms = r[["Mean Sq"]], stat = f, p = stats::pf(f, r[["Df"]], dfe, lower.tail = FALSE), stringsAsFactors = FALSE) }))
  main_eff <- effects[!(unrep & !effects$main), , drop = FALSE]
  tabdf <- data.frame(Source = c(if (!is.null(nrows)) nrows$label, ps_effname(main_eff$label, main_eff$code), "Error", "Total"),
                      df = c(if (!is.null(nrows)) nrows$df, main_eff$df, dfe, nrow(d) - 1),
                      `Sum of squares` = ps_fmt(c(if (!is.null(nrows)) nrows$ss, main_eff$ss, sse, sst), 6),
                      `Mean square` = c(if (!is.null(nrows)) ps_fmt(nrows$ms, 6), ps_fmt(main_eff$ms, 6), ps_fmt(mse, 6), ""),
                      F0 = c(if (!is.null(nrows)) ps_fmt(nrows$stat, 5), ps_fmt(main_eff$stat, 5), "", ""),
                      `P-value` = c(if (!is.null(nrows)) ps_p(nrows$p), ps_p(main_eff$p), "", ""), check.names = FALSE)
  ph_main <- lapply(Filter(function(e) e$main, ef), function(e) posthoc_all(fit, d, e$roles, mse, dfe, a, conf, dunnett = FALSE))
  an <- list(table = effects, nuis = nrows, sse = sse, dfe = dfe, mse = mse, sst = sst, dft = nrow(d) - 1)
  lines <- ps_fact_formula_lines(kind, st, d, effects, nrows, sse, dfe, mse, sst, nonadd)
  vc <- NULL
  if (kind == "factb" && !is.null(nrows)) {
    msb <- nrows$ms[nrows$term == "block"]; m <- nlevels(d$block); T <- prod(vapply(st$ffacs, function(r) nlevels(d[[r]]), 0L))
    vc <- list(msb = msb, mse = mse, ncell = T, m = m, raw = (msb - mse) / T, value = max(0, (msb - mse) / T), F = msb / mse,
               p = stats::pf(msb / mse, m - 1, dfe, lower.tail = FALSE), re = ((m - 1) * msb + m * (T - 1) * mse) / ((m * T - 1) * mse), df = m - 1)
  }
  best <- effects[which.min(effects$p), ]
  t <- mk_test("anova", ps_param_name(kind), "param", "F", best$stat, best$p, NULL, NA, df = sprintf("%d, %s", best$df, format(best$df2)), dist = "F",
               about = "Each effect is tested against the error mean square.")
  t$df1 <- best$df; t$df2 <- best$df2
  c(out, list(t = t, fit = fit, effects = effects, an = an, anova_df = tabdf, effects_df = ps_fact_effects_df(effects), ph_main = ph_main, formula = lines,
              varcomp = vc, nonadd = nonadd, nonadd_df = if (!is.null(nonadd)) data.frame(Source = c("Nonadditivity (Tukey, 1 df)", "Remainder (error)", "Total of the two"),
                df = c(1, nonadd$rem_df, 1 + nonadd$rem_df), `Sum of squares` = ps_fmt(c(nonadd$ss, nonadd$rem_ss, sse), 6),
                `Mean square` = c(ps_fmt(nonadd$ss, 6), ps_fmt(nonadd$rem_ms, 6), ""), F0 = c(ps_fmt(effects$stat[!effects$main], 5), "", ""),
                `P-value` = c(ps_p(effects$p[!effects$main]), "", ""), check.names = FALSE)))
}

ps_fact_formula_lines <- function(kind, st, d, effects, nrows, sse, dfe, mse, sst, nonadd) {
  f <- function(x, k = 7) ps_fmt(x, k); N <- nrow(d); nf <- length(st$ffacs); lv <- vapply(st$ffacs, function(r) nlevels(d[[r]]), 0L)
  head <- c(sprintf("N = %d observations; %s treatment combinations; ȳ... = %s", N, paste(lv, collapse = " × "), f(mean(d$y), 6)),
            sprintf("SS_T = Σ y² − y...²/N = %s − %s = %s", f(sum(d$y^2), 8), f(sum(d$y)^2 / N, 8), f(sst)))
  def <- if (isTRUE(st$unrep)) "SS_A = b Σ (ȳᵢ. − ȳ..)²,   SS_B = a Σ (ȳ.ⱼ − ȳ..)²,   SS_E = SS_T − SS_A − SS_B"
         else if (nf == 2 && kind %in% c("fact", "factb")) "SS_A = r b Σ (ȳᵢ.. − ȳ...)²,   SS_B = r a Σ (ȳ.ⱼ. − ȳ...)²,   SS_AB = r Σ Σ (ȳᵢⱼ. − ȳᵢ.. − ȳ.ⱼ. + ȳ...)²,   SS_E = SS_T − (the other sums of squares)"
         else if (nf > 3) "Each sum of squares comes from the ANOVA decomposition of the effect means (the main effects and the interactions listed below); SS_E = SS_T − (the other sums of squares)"
         else "Each sum of squares comes from the ANOVA decomposition of the effect means (A, B, C, AB, AC, BC, ABC); SS_E = SS_T − (the other sums of squares)"
  eff <- sprintf("SS_%s = %s on %d df,   MS_%s = %s,   F0 = MS_%s / MS_E = %s / %s = %s", effects$code, f(effects$ss), effects$df, effects$code, f(effects$ms, 6), effects$code,
                 f(effects$ms, 6), f(ifelse(effects$main | !isTRUE(st$unrep), mse, nonadd$rem_ms %||% mse), 6), f(effects$stat, 5))
  blk <- if (!is.null(nrows)) sprintf("SS_%s = %s on %d df,   MS = %s", sub(" .*", "", nrows$label), f(nrows$ss), nrows$df, f(nrows$ms, 6))
  pooled <- if (isTRUE(st$cpool)) sprintf("One observation per combination: SS_E is the sum of squares of the %d effects put into the error (%s), on %d df.", length(st$pool_codes), paste(st$pool_codes, collapse = ", "), dfe)
            else if (isTRUE(st$pool)) sprintf("One observation per combination: SS_E is the pooled sum of squares of the three-factor and higher interactions (%d df).", dfe)
  c(head, def, blk, pooled, eff, sprintf("SS_E = %s on %d df,   MS_E = SS_E / df = %s", f(sse), dfe, f(mse, 6)))
}

# ---------- Rank tests (the non-parametric restart) ----------

# Sums of squares per term from an anova on a response, with the effect rows named by term.
ps_fact_ss <- function(y, d, fm) {
  dd <- d; dd$.r <- y
  at <- suppressWarnings(stats::anova(stats::lm(stats::as.formula(paste(".r ~", paste(deparse(fm[[length(fm)]], width.cutoff = 500), collapse = ""))), data = dd)))
  at[rownames(at) != "Residuals", c("Df", "Sum Sq"), drop = FALSE]
}

ps_fact_rank <- function(out, kind, test, st, meta) {
  a <- out$alpha; d <- st$d; ef <- out$ef; unrep <- out$unrep
  codes <- if (unrep) ps_fact_unrep_codes(ef) else names(ef)
  fm_eff <- stats::as.formula(paste("~", ps_fact_rhs(st)))
  fm_y <- stats::as.formula(paste("y ~", ps_fact_rhs(st)))
  stat_name <- switch(test, kwf = "H", friedmanf = "χ²r", quadef = "H"); N <- nrow(d)
  rank_rows <- NULL; extra <- list(); lines <- character(0)
  if (test == "kwf") {
    rk <- rank(d$y); mst <- sum((rk - mean(rk))^2) / (N - 1)
    ss <- ps_fact_ss(rk, d, fm_y); H <- ss[, "Sum Sq"] / mst; names(H) <- rownames(ss)
    units <- d; units$score <- rk; extra$units <- units; extra$N <- N
    # The lecture (slides 150-151, 94, 100, 169): a Kruskal-Wallis test on the groups of every effect, the levels of a factor for a main effect and
    # the combinations of the factors for an interaction (kruskal.test(Y ~ interaction(A, B))). With one observation per combination the combinations
    # cannot be compared this way, so the interaction is then taken from the rank ANOVA (the sum of squares of the interaction on the ranks).
    direct <- lapply(stats::setNames(codes, codes), function(cd) { e <- ef[[cd]]; grp <- interaction(d[e$roles], drop = TRUE)
      ok <- nlevels(grp) > 1 && (length(e$roles) == 1 || (!isTRUE(unrep) && !isTRUE(out$pool) && all(table(grp) >= 2)))
      if (!ok) return(NULL); kt <- stats::kruskal.test(rk, grp); list(H = unname(kt$statistic), df = nlevels(grp) - 1, groups = nlevels(grp)) })
    extra$direct <- direct
    inter <- Filter(function(cd) !ef[[cd]]$main && !is.null(direct[[cd]]), codes)
    lines <- c(sprintf("Rank all N = %d observations together (ties get the average rank); the variance of the ranks is MS_T = %s.", N, ps_fmt(mst, 6)),
               "Every effect is tested with the Kruskal-Wallis statistic H = 12 / (N(N + 1)) Σ Rᵢ²/nᵢ − 3(N + 1) (corrected for ties) on the groups of that effect: the levels of a factor for a main effect, the combinations of the factors for an interaction, as in the lecture's R code (kruskal.test(Y ~ interaction(A, B))). H is compared with the χ² distribution with (number of groups − 1) df.",
               if (length(inter)) { hi <- vapply(inter, function(cd) unname(H[ef[[cd]]$term]), 0); di <- vapply(inter, function(cd) unname(ss[ef[[cd]]$term, "Df"]), 0)
                 sprintf("An interaction tested this way compares all its combinations together, so it also contains the main effects. For reference, the interaction alone (rank ANOVA): %s.",
                         paste(sprintf("%s H = %s on %d df, p = %s", inter, ps_fmt(hi, 4), as.integer(di), ps_p(stats::pchisq(hi, di, lower.tail = FALSE))), collapse = ";  ")) })
    rank_src <- list(kind = "obs", score = rk)
  } else if (test == "quadef") {
    bm <- stats::lm(stats::as.formula(paste("y ~", paste(ps_fact_nuis(kind), collapse = " + "))), data = d)
    rk <- rank(stats::residuals(bm)); mst <- sum((rk - mean(rk))^2) / (N - 1)
    ss <- ps_fact_ss(rk, d, fm_y); H <- ss[, "Sum Sq"] / mst; names(H) <- rownames(ss)
    units <- d; units$score <- rk; extra$units <- units; extra$N <- N
    B <- PS_PERM_B; old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()); set.seed(1)
    X <- stats::model.matrix(fm_y, data = d); qx <- qr(X); asg <- attr(X, "assign")
    termlab <- attr(stats::terms(fm_y), "term.labels")
    cnt <- vapply(seq_len(B), function(b) { q <- qr.qty(qx, sample(rk))[seq_len(qx$rank)]; vapply(seq_along(termlab), function(i) sum(q[asg[qx$pivot[seq_len(qx$rank)]] == i]^2), 0) }, numeric(length(termlab)))
    obs <- vapply(seq_along(termlab), function(i) sum(qr.qty(qx, rk)[seq_len(qx$rank)][asg[qx$pivot[seq_len(qx$rank)]] == i]^2), 0)
    if (!is.null(old)) assign(".Random.seed", old, envir = globalenv())
    nullH <- cnt / mst; obsH <- obs / mst      # the permutation distribution of H of every effect (the ranks are shuffled among the units)
    permp <- stats::setNames((1 + rowSums(nullH >= obsH - 1e-9)) / (B + 1), termlab)
    extra$perm <- permp; extra$perm_B <- B
    extra$perm_crit <- stats::setNames(apply(nullH, 1, stats::quantile, probs = 1 - a, type = 1, names = FALSE), termlab)
    extra$perm_null <- stats::setNames(lapply(seq_along(termlab), function(i) nullH[i, ]), termlab)
    cd_term <- vapply(codes, function(cd) ef[[cd]]$term, "")
    lines <- c(sprintf("Fit the blocking factors only (%s) and rank the N = %d residuals; MS_T = variance of these ranks = %s.", paste(vapply(ps_fact_nuis(kind), function(r) ps_lab(meta, r), ""), collapse = ", "), N, ps_fmt(mst, 6)),
               "H for an effect = (sum of squares of the ranked residuals for that effect) / MS_T (class approach: Quade).",
               sprintf("Permutation test (as in the lecture): the ranked residuals are shuffled among the units %s times and H of each effect is recomputed; p = (1 + number of H* ≥ H) / (B + 1). Permutation p-values: %s",
                       format(B, big.mark = ","), paste(sprintf("%s %s", codes, ps_p(permp[cd_term])), collapse = ";  ")),
               sprintf("The critical value of each effect is the %g%% point of its permutation distribution. For comparison, the χ² approximation gives: %s", 100 * (1 - a),
                       paste(sprintf("%s %s", codes, ps_p(stats::pchisq(H[cd_term], ss[cd_term, "Df"], lower.tail = FALSE))), collapse = ";  ")))
    rank_src <- list(kind = "obs", score = rk)
  } else {
    cells <- interaction(d[st$ffacs], drop = TRUE, lex.order = FALSE)
    cell_tab <- unique(d[st$ffacs]); cell_tab$cell <- interaction(cell_tab[st$ffacs], drop = TRUE)
    ym <- tapply(d$y, list(d$block, cells), mean); ym <- ym[stats::complete.cases(ym), , drop = FALSE]; m <- nrow(ym); Tn <- ncol(ym)
    R <- t(apply(ym, 1, rank)); Rcell <- colSums(R)
    ct <- cell_tab[match(colnames(ym), as.character(cell_tab$cell)), , drop = FALSE]; ct$score <- as.numeric(Rcell)
    tie_sum <- sum(apply(ym, 1, function(v) { t <- table(v); sum(t^3 - t) })); corr <- 1 - tie_sum / (m * (Tn^3 - Tn))
    ss <- ps_fact_ss(ct$score, ct, fm_y)
    H <- 12 * ss[, "Sum Sq"] / (m * Tn * (Tn + 1)) / corr; names(H) <- rownames(ss)
    extra$cells <- ct; extra$m <- m; extra$T <- Tn; extra$ym <- ym
    lines <- c(sprintf("Rank the %d treatment combinations within each of the m = %d blocks (ties get the average rank), then add the ranks of each combination over the blocks.", Tn, m),
               "χ²r for an effect = 12 × (sum of squares of the combination rank sums for that effect) / (m T (T + 1)), with T = number of combinations.",
               "For a main effect this is the Friedman-type statistic built from the rank sum of each level; the interaction uses the rank sums after removing the main effects.",
               if (corr < 1) sprintf("Correction for ties within blocks: divide by %s.", ps_fmt(corr, 5)))
    rank_src <- list(kind = "cell", score = ct$score)
    if (m < nlevels(d$block)) lines <- c(sprintf("%d blocks with a missing value are left out.", nlevels(d$block) - m), lines)
  }
  eff <- do.call(rbind, lapply(codes, function(cd) { e <- ef[[cd]]; df <- ss[e$term, "Df"]
    data.frame(code = cd, term = e$term, label = e$label, main = e$main, df = df, df2 = NA_real_, ss = ss[e$term, "Sum Sq"], ms = NA_real_, stat = unname(H[e$term]),
               p = stats::pchisq(unname(H[e$term]), df, lower.tail = FALSE), crit = stats::qchisq(1 - a, df), alpha = a, stringsAsFactors = FALSE) }))
  rownames(eff) <- NULL
  perm <- identical(test, "quadef")
  if (identical(test, "kwf")) for (i in seq_len(nrow(eff))) { dd <- extra$direct[[eff$code[i]]]
    if (!is.null(dd)) { eff$stat[i] <- dd$H; eff$df[i] <- dd$df; eff$p[i] <- stats::pchisq(dd$H, dd$df, lower.tail = FALSE); eff$crit[i] <- stats::qchisq(1 - a, dd$df) } }
  if (perm) { eff$chisq_p <- eff$p; eff$p <- unname(extra$perm[eff$term]); eff$crit <- unname(extra$perm_crit[eff$term]) }
  best <- eff[which.min(eff$p), ]
  t <- mk_test(test, ps_np_name(kind), "nonpar", stat_name, best$stat, best$p, NULL, NA, df = best$df, dist = if (perm) "perm" else "chisq", about = "Rank test for each effect.")
  t$df1 <- best$df
  # mean-rank tables: one per main effect, plus the combinations
  src <- if (test == "friedmanf") extra$cells else extra$units
  rt <- lapply(Filter(function(e) e$main, ef[codes]), function(e) {
    g <- src[[e$roles]]; sc <- src$score
    if (test == "friedmanf") data.frame(Level = levels(g), `Combinations` = as.integer(table(g)), `Rank sum` = ps_fmt(tapply(sc, g, sum), 6), `Mean rank` = ps_fmt(tapply(sc, g, sum) / (extra$m * as.integer(table(g))), 4), check.names = FALSE)
    else data.frame(Level = levels(g), n = as.integer(table(g)), `Rank sum` = ps_fmt(tapply(sc, g, sum), 6), `Mean rank` = ps_fmt(tapply(sc, g, mean), 4), check.names = FALSE) })
  c(out, list(t = t, effects = eff, effects_df = ps_fact_effects_df(eff, stat_name, perm), formula = lines, rank_tables = rt, rank = c(extra, list(src = src, test = test)),
              stat_name = stat_name))
}

# ---------- One effect as a single test, for the decision step ----------

ps_fact_effect_res <- function(res, code) {
  e <- res$effects[res$effects$code == code, ]
  r <- res; anova_t <- res$test %in% c("anova", "splitrank")
  name <- if (identical(res$test, "anova")) sprintf("F test for %s", e$label) else sprintf("%s for %s", ps_np_short(res$kind), e$label)
  r$t <- mk_test(res$test, name, if (identical(res$test, "anova")) "param" else "nonpar", if (anova_t) "F" else res$stat_name, e$stat, e$p, NULL, NA,
                 df = if (anova_t) sprintf("%d, %s", e$df, format(e$df2)) else e$df, dist = if (anova_t) "F" else if (identical(res$test, "quadef")) "perm" else "chisq")
  r$dist <- r$t$dist; r$df1 <- e$df; r$df2 <- if (anova_t) e$df2 else NA; r$t$df1 <- e$df; r$t$df2 <- r$df2
  if (identical(r$dist, "perm")) { r$perm_dist <- res$rank$perm_null[[e$term]]; r$perm_crit <- res$rank$perm_crit[[e$term]] }
  r$p <- e$p; r$reject <- e$p < res$alpha
  ph <- if (identical(res$test, "anova") && e$main) res$ph_main[[code]] else NULL
  r$ci_tab <- if (!is.null(ph)) ph$methods$tukey else NULL; r$ci_name <- "Tukey"
  r
}

# ---------- Post-hoc ----------

# Dunnett's test for any family of groups with a named control: every group against the control,
# with the simultaneous critical value from the multivariate t distribution.
ps_dunnett_family <- function(lev, means, n, ctrl, mse, dfe, alpha, conf) {
  oth <- setdiff(lev, ctrl); k <- length(oth)
  diff <- unname(means[oth] - means[ctrl]); se <- unname(sqrt(mse * (1 / n[oth] + 1 / n[ctrl]))); tst <- diff / se
  if (k == 1) { crit <- stats::qt(1 - (1 - conf) / 2, dfe); p <- 2 * stats::pt(-abs(tst), dfe) }
  else {
    corr <- outer(seq_len(k), seq_len(k), function(i, j) (1 / n[ctrl]) / sqrt((1 / n[oth[i]] + 1 / n[ctrl]) * (1 / n[oth[j]] + 1 / n[ctrl]))); diag(corr) <- 1
    set.seed(1)
    crit <- as.numeric(mvtnorm::qmvt(conf, tail = "both.tails", df = dfe, corr = corr)$quantile)
    p <- vapply(abs(tst), function(t) { set.seed(1); 1 - as.numeric(mvtnorm::pmvt(lower = rep(-t, k), upper = rep(t, k), df = dfe, corr = corr)) }, 0)
  }
  data.frame(pair = paste(oth, "−", ctrl), i = ctrl, j = oth, diff = diff, se = se, stat = tst, p = pmax(p, 0), lwr = diff - crit * se, upr = diff + crit * se, stringsAsFactors = FALSE)
}

# Tables for one family of comparisons, in the layout of the other post-hoc steps.
ps_fact_ph_format <- function(tab, centre, letters, conf, alpha, method, rank_based = FALSE, within = NULL, centre_name = "Mean") {
  tab$signif <- tab$p < alpha
  ord <- names(sort(centre, decreasing = TRUE))
  df <- data.frame(Comparison = tab$pair, Difference = if (!is.null(tab$diff)) ps_fmt(tab$diff) else "—",
                   CI = if (!is.null(tab$lwr)) sprintf("[%s, %s]", ps_fmt(tab$lwr), ps_fmt(tab$upr)) else "—",
                   `Adjusted p` = ps_p(tab$p), Result = ifelse(tab$signif, "Different", "Not different"), check.names = FALSE)
  if (method == "lsd") names(df)[4] <- "p-value"
  if (rank_based) { names(df)[2] <- "Mean rank difference"; df$CI <- NULL } else if (!is.null(tab$lwr)) names(df)[3] <- sprintf("%g%% CI", 100 * conf)
  grp <- if (method == "dunnett") data.frame(Level = ord, Centre = ps_fmt(centre[ord]), `Compared with the control` = "", check.names = FALSE)
         else data.frame(Level = ord, Centre = ps_fmt(centre[ord]), Group = unname(letters[ord]), check.names = FALSE)
  names(grp)[2] <- centre_name
  if (!is.null(within)) { df <- cbind(Within = rep(within[1], nrow(df)), df); grp <- cbind(Within = rep(within[1], nrow(grp)), grp) }
  list(table = df, groups = grp, raw = tab)
}

# All the comparison families an effect needs: the levels of its factor (a main effect), or the
# levels of each factor within the levels of the others (the simple effects of an interaction).
ps_fact_families <- function(res, code) {
  e <- res$ef[[code]]; d <- res$d; roles <- e$roles
  dirs <- if (length(roles) == 1) roles else roles
  lapply(dirs, function(w) {
    others <- setdiff(roles, w)
    combos <- if (length(others)) unique(d[others]) else data.frame(.x = 1)
    list(w = w, others = others, combos = combos)
  })
}
ps_fact_within_label <- function(res, others, combo) if (!length(others)) NULL else paste(vapply(others, function(r) sprintf("%s = %s", res$flabs[[r]], as.character(combo[[r]])), ""), collapse = ", ")
ps_fact_subset <- function(d, others, combo) if (!length(others)) d else d[Reduce(`&`, lapply(others, function(r) d[[r]] == combo[[r]])), , drop = FALSE]

# Split-plot: the error of one family of comparisons. A whole-plot factor compared within whole-plot factors only uses the
# whole-plot error; anything that involves a subplot factor uses the subplot error.
ps_split_family_error <- function(res, fm, plain = FALSE) {
  an <- res$an
  if (isTRUE(res$split) && plain && !is.null(an$plain)) list(ms = an$plain$ms, df = an$plain$df, which = "plain ANOVA error, as in the lecture")
  else if (isTRUE(res$split) && fm$w %in% res$wp && all(fm$others %in% res$wp)) list(ms = an$wp$ms, df = an$wp$df, which = "whole-plot error")
  else if (isTRUE(res$split)) list(ms = an$sp$ms, df = an$sp$df, which = "subplot error")
  else list(ms = an$mse, df = an$dfe, which = "error")
}

ps_fact_posthoc <- function(res, code, method) {
  a <- res$alpha; conf <- res$conf; e <- res$ef[[code]]; d <- if (identical(res$test, "splitrank")) res$d_rank else res$d
  if (res$test %in% c("anova", "splitrank")) {
    an <- res$an; split_rank <- identical(res$test, "splitrank"); fams <- ps_fact_families(res, code); note <- NULL
    ctrl <- res$control; ctrl_role <- if (!is.null(ctrl)) { h <- res$ffacs[vapply(res$ffacs, function(r) ctrl %in% levels(d[[r]]), TRUE)]; if (length(h)) h[1] else NULL }
    blocks <- lapply(fams, function(fm) {
      w <- fm$w; use <- if (identical(method, "tukeyplain")) "tukey" else method; fb <- FALSE; plain <- identical(method, "tukeyplain")
      if (method == "dunnett" && !identical(w, ctrl_role)) { use <- "tukey"; fb <- TRUE }
      parts <- lapply(seq_len(nrow(fm$combos)), function(i) {
        combo <- fm$combos[i, , drop = FALSE]; dsub <- ps_fact_subset(d, fm$others, combo); dsub[[w]] <- droplevels(dsub[[w]])
        within <- ps_fact_within_label(res, fm$others, combo)
        if (use == "dunnett") {
          lev <- levels(dsub[[w]]); mn <- tapply(dsub$y, dsub[[w]], mean); n <- tapply(dsub$y, dsub[[w]], length)
          er <- ps_split_family_error(res, fm, plain); tab <- ps_dunnett_family(lev, mn, n, ctrl, er$ms, er$df, a, conf)
          f <- ps_fact_ph_format(tab, mn, NULL, conf, a, "dunnett", within = if (!is.null(within)) rep(within, nrow(tab)))
          f$groups <- data.frame(Level = lev, Mean = ps_fmt(mn[lev]), `Compared with the control` = ifelse(lev == ctrl, "Control", ifelse(lev %in% tab$j[tab$p < a], "Differs from the control", "Same as the control")), check.names = FALSE)
          if (!is.null(within)) f$groups <- cbind(Within = rep(within, nrow(f$groups)), f$groups)
        } else {
          er <- ps_split_family_error(res, fm, plain)
          ph <- posthoc_all(res$fit, dsub, w, er$ms, er$df, a, conf, dunnett = FALSE)
          tab <- ph$methods[[use]]; mn <- stats::setNames(ph$means$mean, ph$means$level)
          f <- ps_fact_ph_format(tab, mn, ph$letters[[use]], conf, a, use, within = if (!is.null(within)) rep(within, nrow(tab)), centre_name = if (split_rank) "Mean rank" else "Mean")
        }
        if (!is.null(within)) f$raw$pair <- paste0(f$raw$pair, "  [", within, "]")
        f
      })
      tabs <- do.call(rbind, lapply(parts, function(p) p$table)); raw <- do.call(rbind, lapply(parts, function(p) p$raw))
      grp <- do.call(rbind, lapply(parts, function(p) { g <- p$groups; names(g) <- names(parts[[1]]$groups); g }))
      list(title = paste0(if (length(fm$others)) sprintf("%s compared within each combination of %s", res$flabs[[w]], paste(res$flabs[fm$others], collapse = " × "))
                   else sprintf("Levels of %s", res$flabs[[w]]), if (isTRUE(res$split)) { er <- ps_split_family_error(res, fm, identical(method, "tukeyplain")); sprintf(" (%s, df = %d)", er$which, er$df) } else ""),
           table = tabs, groups = grp, raw = raw, fallback = fb, role = w)
    })
    return(list(code = code, label = e$label, main = e$main, blocks = blocks, method = method))
  }
  ps_fact_np_posthoc(res, code, method)
}

# Rank-based comparisons: Dunn (global ranks), Wilcoxon rank-sum (ranked residuals), Nemenyi and
# Wilcoxon signed-rank (Friedman, ranks within blocks).
ps_fact_np_posthoc <- function(res, code, method) {
  a <- res$alpha; e <- res$ef[[code]]; rk <- res$rank; test <- rk$test; fams <- ps_fact_families(res, code)
  U <- rk$src; adj <- if (method == "dunnbonf" || method %in% c("wilcox", "wilcoxrs")) "bonferroni" else "holm"
  blocks <- lapply(fams, function(fm) {
    w <- fm$w
    parts <- lapply(seq_len(nrow(fm$combos)), function(i) {
      combo <- fm$combos[i, , drop = FALSE]; usub <- ps_fact_subset(U, fm$others, combo); g <- droplevels(usub[[w]]); lev <- levels(g); k <- length(lev)
      within <- ps_fact_within_label(res, fm$others, combo); P <- pair_index(k); sc <- usub$score
      if (test == "friedmanf") {
        m <- rk$m; Tn <- rk$T; ng <- as.integer(table(g)); names(ng) <- lev; Rg <- tapply(sc, g, sum)
        if (method == "nemenyi") {
          dif <- unname(Rg[P$j] - Rg[P$i]); gg <- unname(ng[P$i]); q <- abs(dif) / sqrt(m * gg * Tn * (Tn + 1) / 12)
          p <- stats::ptukey(q, nmeans = k, df = Inf, lower.tail = FALSE); diffm <- dif / (m * gg)
        } else {
          cells <- rk$cells; ym <- rk$ym
          gm <- vapply(lev, function(l) { keep <- cells[[w]] == l; for (r in fm$others) keep <- keep & cells[[r]] == combo[[r]]; rowMeans(ym[, which(keep), drop = FALSE]) }, numeric(nrow(ym)))
          p <- vapply(seq_along(P$i), function(x) tryCatch(suppressWarnings(stats::wilcox.test(gm[, P$j[x]], gm[, P$i[x]], paired = TRUE, exact = NULL)$p.value), error = function(e) NA_real_), 0)
          p <- stats::p.adjust(p, "bonferroni"); diffm <- unname((Rg[P$j] - Rg[P$i]) / (m * ng[P$j]))
        }
        centre <- Rg / (m * ng)
      } else {
        N <- rk$N; Rbar <- tapply(sc, g, mean); ni <- as.integer(table(g)); ties <- table(rk$units$score); tc <- sum(ties^3 - ties) / (12 * (N - 1))
        if (method %in% c("dunn", "dunnbonf")) {
          z <- unname((Rbar[P$j] - Rbar[P$i]) / sqrt((N * (N + 1) / 12 - tc) * (1 / ni[P$i] + 1 / ni[P$j]))); p <- stats::p.adjust(2 * stats::pnorm(-abs(z)), adj)
        } else p <- stats::p.adjust(vapply(seq_along(P$i), function(x) tryCatch(suppressWarnings(stats::wilcox.test(sc[g == lev[P$j[x]]], sc[g == lev[P$i[x]]], exact = NULL)$p.value), error = function(e) NA_real_), 0), "bonferroni")
        diffm <- unname(Rbar[P$j] - Rbar[P$i]); centre <- Rbar
      }
      tab <- data.frame(pair = paste(lev[P$j], "−", lev[P$i]), i = lev[P$i], j = lev[P$j], diff = diffm, p = p, stringsAsFactors = FALSE)
      lt <- cld_letters(lev, as.numeric(centre), tab$i[tab$p < a], tab$j[tab$p < a])
      f <- ps_fact_ph_format(tab, centre, lt, res$conf, a, method, rank_based = TRUE, within = if (!is.null(within)) rep(within, nrow(tab)), centre_name = "Mean rank")
      if (!is.null(within)) f$raw$pair <- paste0(f$raw$pair, "  [", within, "]")
      f
    })
    list(title = if (length(fm$others)) sprintf("%s compared within each combination of %s", res$flabs[[w]], paste(res$flabs[fm$others], collapse = " × ")) else sprintf("Levels of %s", res$flabs[[w]]),
         table = do.call(rbind, lapply(parts, function(p) p$table)), groups = do.call(rbind, lapply(parts, function(p) { g <- p$groups; names(g) <- names(parts[[1]]$groups); g })),
         raw = do.call(rbind, lapply(parts, function(p) p$raw)), fallback = FALSE, role = w)
  })
  # Kruskal-Wallis interaction (the lecture's dunnTest(Y ~ Interaction)): Dunn's test on every pair of the combinations of the factors
  if (identical(test, "kwf") && !e$main && !is.null(rk$direct[[code]])) {
    grp <- interaction(U[e$roles], drop = TRUE, sep = " · "); lev <- levels(grp); k <- length(lev); P <- pair_index(k); sc <- U$score; N <- rk$N
    Rbar <- tapply(sc, grp, mean); n <- tapply(sc, grp, length); ties <- table(sc); tc <- sum(ties^3 - ties) / (12 * (N - 1))
    z <- unname((Rbar[P$j] - Rbar[P$i]) / sqrt((N * (N + 1) / 12 - tc) * (1 / n[P$i] + 1 / n[P$j]))); p <- stats::p.adjust(2 * stats::pnorm(-abs(z)), adj)
    tab <- data.frame(pair = paste(lev[P$j], "−", lev[P$i]), i = lev[P$i], j = lev[P$j], diff = unname(Rbar[P$j] - Rbar[P$i]), p = p, stringsAsFactors = FALSE)
    lt <- cld_letters(lev, as.numeric(Rbar), tab$i[tab$p < a], tab$j[tab$p < a])
    f <- ps_fact_ph_format(tab, Rbar, lt, res$conf, a, method, rank_based = TRUE, centre_name = "Mean rank")
    blocks <- c(list(list(title = sprintf("All pairs of the %d combinations of %s (Dunn's test, as in the lecture)", k, paste(res$flabs[e$roles], collapse = " × ")), table = f$table, groups = f$groups,
                          raw = f$raw, fallback = FALSE, role = ".cells")), blocks)
  }
  list(code = code, label = e$label, main = e$main, blocks = blocks, method = method)
}

# ---------- Plots ----------

# Main effect: the means of each level. Interaction: lines for the levels of the second factor
# (and a panel for each level of a third), so parallel lines show no interaction.
ps_plot_fact_effect <- function(res, code) {
  e <- res$ef[[code]]; d <- res$d; r <- e$roles; ylab <- paste0(res$resp, if (nzchar(res$unit)) paste0(" (", res$unit, ")") else "")
  cells <- stats::aggregate(d$y, d[r], mean); names(cells)[ncol(cells)] <- "m"
  if (length(r) >= 3) cells$panel <- do.call(paste, c(lapply(r[-(1:2)], function(x) paste(res$flabs[[x]], "=", cells[[x]])), sep = ", "))
  if (length(r) == 1) {
    ggplot(cells, aes(.data[[r]], m, group = 1)) + geom_line(colour = GREEN, linewidth = 1) + geom_point(colour = GREEN, size = 3.4) +
      geom_jitter(data = d, aes(.data[[r]], y), width = .06, height = 0, colour = PETROL, alpha = .35, size = 1.8, inherit.aes = FALSE) +
      labs(x = res$flabs[[r]], y = paste("Mean", tolower(ylab)), subtitle = "Dots: observations · Line: level means") + theme_sds() + theme(plot.subtitle = element_text(colour = INK, size = 10.5))
  } else {
    cols <- stats::setNames(sample_cols(nlevels(d[[r[2]]])), levels(d[[r[2]]]))
    p <- ggplot(cells, aes(.data[[r[1]]], m, colour = .data[[r[2]]], group = .data[[r[2]]])) + geom_line(linewidth = 1) + geom_point(size = 3) +
      scale_colour_manual(values = cols, name = res$flabs[[r[2]]]) + labs(x = res$flabs[[r[1]]], y = paste("Mean", tolower(ylab)),
        subtitle = "Parallel lines: no interaction · Non-parallel or crossing lines: interaction") + theme_sds() + theme(plot.subtitle = element_text(colour = INK, size = 10.5), legend.position = "right")
    if (length(r) >= 3) p <- p + facet_wrap(~ panel)
    p
  }
}

# ---------- Plots for the information step (before any test is run) ----------

ps_fact_ylab <- function(st, meta) paste0(st$roles$response, if (nzchar(meta$labels$unit %||% "")) paste0(" (", meta$labels$unit, ")") else "")
ps_fact_flab <- function(st, meta) ps_fact_flabs(st, meta)

# Main-effects plot: the mean response at each level of each factor, one panel per factor,
# with the grand mean as a dashed line. A steep line means a large main effect.
ps_plot_fact_main <- function(st, meta) {
  d <- st$d; f <- st$ffacs; fl <- ps_fact_flab(st, meta); gm <- mean(d$y)
  dd <- do.call(rbind, lapply(f, function(r) {
    m <- stats::aggregate(y ~ level, data = data.frame(y = d$y, level = d[[r]]), FUN = mean)
    data.frame(panel = fl[[r]], level = as.character(m$level), mean = m$y, stringsAsFactors = FALSE)
  }))
  dd$panel <- factor(dd$panel, levels = unname(fl)); dd$level <- factor(dd$level, levels = unique(dd$level))
  ggplot(dd, aes(level, mean, group = panel)) + geom_hline(yintercept = gm, colour = RED, linetype = "dashed") +
    geom_line(colour = GREEN, linewidth = 1) + geom_point(colour = GREEN, size = 3.4) +
    facet_wrap(~ panel, scales = "free_x", nrow = 1) +
    labs(x = "Level", y = paste("Mean", tolower(ps_fact_ylab(st, meta))), subtitle = "Dashed red: grand mean · Green: mean at each level") +
    theme_sds() + theme(plot.subtitle = element_text(colour = INK, size = 10.5), panel.spacing.x = grid::unit(14, "pt"))
}

# Interaction plots: for every pair of factors, the cell means against one factor with a line per level of
# the other. Parallel lines: no interaction. Lines that cross or fan out: an interaction.
ps_plot_fact_inter <- function(st, meta) {
  d <- st$d; f <- st$ffacs; fl <- ps_fact_flab(st, meta); pairs <- utils::combn(f, 2, simplify = FALSE)
  dd <- do.call(rbind, lapply(pairs, function(pr) {
    m <- stats::aggregate(y ~ x + g, data = data.frame(y = d$y, x = d[[pr[1]]], g = d[[pr[2]]]), FUN = mean)
    data.frame(panel = sprintf("%s × %s", fl[[pr[1]]], fl[[pr[2]]]), x = as.character(m$x), g = as.character(m$g), mean = m$y, stringsAsFactors = FALSE)
  }))
  dd$panel <- factor(dd$panel, levels = unique(dd$panel)); dd$x <- factor(dd$x, levels = unique(dd$x))
  one <- length(pairs) == 1; ng <- length(unique(dd$g))
  p <- ggplot(dd, aes(x, mean, colour = g, group = interaction(panel, g))) + geom_line(linewidth = 1) + geom_point(size = 3) +
    scale_colour_manual(values = sample_cols(ng)[seq_len(ng)], breaks = unique(dd$g), name = if (one) fl[[pairs[[1]][2]]] else "Second factor") +
    labs(x = if (one) fl[[pairs[[1]][1]]] else "Level of the first factor named in the panel", y = paste("Mean", tolower(ps_fact_ylab(st, meta))),
         subtitle = if (one) "Parallel lines: no interaction · Crossing or fanning lines: interaction" else "One line per level of the second factor (labelled) · Parallel: no interaction") +
    theme_sds() + theme(plot.subtitle = element_text(colour = INK, size = 10.5), legend.position = "right")
  if (!one) {
    last <- do.call(rbind, lapply(split(dd, list(dd$panel, dd$g), drop = TRUE), function(z) z[nrow(z), ]))
    p <- p + facet_wrap(~ panel, scales = "free_x", labeller = ggplot2::label_wrap_gen(22)) + theme(legend.position = "none") +
      geom_text(data = last, aes(label = g), hjust = -0.35, size = 3.3, show.legend = FALSE) +
      scale_x_discrete(expand = ggplot2::expansion(add = c(.4, .9)))
  }
  p
}

# ---------- Two-level designs (2^k): effect estimates and the normal plot of the effects ----------

# TRUE for a completely randomized design whose factors all have exactly two levels.
ps_fact_2level <- function(st) {
  f <- st$ffacs
  length(f) >= 2 && all(vapply(f, function(r) nlevels(st$d[[r]]) == 2, TRUE)) && (!any(c("block", "row", "column", "greek") %in% st$facs) || isTRUE(st$conf))
}

# Effect of every term of the 2^k model in coded units (low = −1, high = +1; the first level of each
# factor is the low level): effect = 2 × coefficient = (mean at +) − (mean at −); SS = N × coefficient².
ps_fact_contrasts <- function(st, meta) {
  d <- st$d; f <- st$ffacs; k <- length(f); N <- nrow(d); codes <- LETTERS[seq_len(k)]
  X <- stats::setNames(as.data.frame(lapply(f, function(r) ifelse(as.integer(d[[r]]) == 2L, 1, -1))), codes)
  X$y <- d$y
  if (isTRUE(st$conf)) X$.block <- d$block
  fit <- stats::lm(stats::as.formula(paste("y ~", if (isTRUE(st$conf)) ".block +" else "", paste(codes, collapse = " * "))), data = X)
  b <- stats::coef(fit); b <- b[!grepl("^\\(Intercept\\)$|^\\.block", names(b)) & !is.na(b)]   # the confounded effects are aliased with the blocks: no coefficient
  nm <- gsub(":", "", names(b)); ord <- nchar(nm)
  lab <- function(cd) if (!is.null(st$frac)) ps_frac_label(st, cd) else if (is.null(meta)) cd else paste(vapply(strsplit(cd, "")[[1]], function(ch) ucfirst(ps_lab(meta, f[match(ch, codes)])), ""), collapse = " × ")
  out <- data.frame(code = nm, order = ord, label = vapply(nm, lab, ""), effect = 2 * unname(b), ss = N * unname(b)^2, stringsAsFactors = FALSE)
  if (!is.null(st$frac)) out$code <- unname(st$frac$leader[out$code])
  out <- out[match(setdiff(ps_fact_codes_st(st), st$conf_codes), out$code), , drop = FALSE]
  tiny <- abs(out$effect) < 1e-9 * max(1, max(abs(out$effect))); out$effect[tiny] <- 0; out$ss[out$ss < 1e-12 * max(1, max(out$ss))] <- 0   # rounding noise
  out$pct <- 100 * out$ss / sum(out$ss)
  rownames(out) <- NULL
  out
}

# Lenth's pseudo standard error and margin of error: a rule of thumb for the effects that stand out
# when there is no pure error (Lenth, Technometrics 1989).
ps_lenth <- function(e) {
  s0 <- 1.5 * stats::median(abs(e)); pse <- 1.5 * stats::median(abs(e)[abs(e) < 2.5 * s0])
  m <- length(e); me <- stats::qt(0.975, m / 3) * pse
  list(pse = pse, me = me)
}

# Normal probability plot of the effects: effects that fall off the line through the small ones are active.
ps_plot_fact_normal <- function(st, meta) {
  ce <- ps_fact_contrasts(st, meta); e <- ce$effect; m <- length(e); o <- order(e)
  dd <- data.frame(effect = e[o], code = ce$code[o], z = stats::qnorm((seq_len(m) - 0.5) / m), stringsAsFactors = FALSE)
  len <- ps_lenth(e); dd$active <- abs(dd$effect) > len$me
  # the line goes through the effects that are not active (they behave like noise centred on zero)
  q <- dd[!dd$active, , drop = FALSE]
  sl <- if (nrow(q) >= 3) unname(stats::coef(stats::lm(effect ~ z, data = q))[2]) else stats::sd(dd$effect); ic <- if (nrow(q) >= 3) unname(stats::coef(stats::lm(effect ~ z, data = q))[1]) else 0
  ggplot(dd, aes(effect, z)) + geom_abline(slope = 1 / sl, intercept = -ic / sl, colour = RED, linetype = "dashed") +
    geom_point(aes(colour = active), size = 3) + scale_colour_manual(values = c(`FALSE` = PETROL, `TRUE` = GREEN), guide = "none") +
    geom_text(data = dd[dd$active, , drop = FALSE], aes(label = code), hjust = -0.35, vjust = 0.4, size = 3.6, colour = INK, fontface = "bold") +
    scale_x_continuous(expand = ggplot2::expansion(mult = c(0.08, 0.18))) +
    labs(x = "Effect estimate (coded −1, +1)", y = "Normal score", subtitle = "Dashed line: noise · Labelled points: effects that stand out (Lenth)") +
    theme_sds() + theme(plot.subtitle = element_text(colour = INK, size = 10.5))
}

# The Q-Q plot used in class for an unreplicated 2^k design: the absolute effects against normal quantiles
# (R's qqnorm of abs(effects)), every point labelled with its effect. The effects that leave the small ones
# at the bottom are the ones that matter; the small ones go into the error.
ps_plot_fact_qq <- function(st, meta) {
  ce <- ps_fact_contrasts(st, meta); a <- abs(ce$effect); q <- stats::qqnorm(a, plot.it = FALSE)
  dd <- data.frame(x = q$x, y = q$y, code = ce$code, stringsAsFactors = FALSE); dd <- dd[order(dd$y), ]
  dd$vj <- ifelse(seq_len(nrow(dd)) %% 2 == 0, -0.9, 1.9)   # alternate above and below so the labels of the small effects stay readable
  big <- dd$y >= stats::quantile(dd$y, 0.75)
  ggplot(dd, aes(x, y)) + geom_point(aes(colour = big), size = 2.8) + scale_colour_manual(values = c(`FALSE` = PETROL, `TRUE` = GREEN), guide = "none") +
    geom_text(aes(label = code, vjust = vj), size = 3.3, colour = INK, check_overlap = FALSE) +
    scale_x_continuous(expand = ggplot2::expansion(mult = 0.1)) + scale_y_continuous(expand = ggplot2::expansion(mult = c(0.08, 0.12))) +
    labs(x = "Theoretical quantiles", y = "Sample quantiles (absolute effects)", subtitle = "Active effects stand away from the small ones · the rest go into the error") +
    theme_sds() + theme(plot.subtitle = element_text(colour = INK, size = 10.5))
}
