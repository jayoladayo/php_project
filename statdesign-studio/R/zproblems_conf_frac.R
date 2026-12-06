# Problem Sets, confounded 2^k designs (Montgomery, Chapter 7) and two-level fractional factorials (Chapter 8).
# Most problems re-use the 2^k tables of Chapter 6 (blocks or a half fraction are selected from the full data, as the
# book asks); the others carry their own tables.

PS_CHAPTERS$ch8 <- list(key = "ch8", num = 8, label = "Confounded 2^k problems", icon = "layers",
  title = "Blocking and confounding in the 2^k design (Montgomery, Chapter 7)",
  blurb = "A 2^k experiment run in blocks that are too small for every run: one or more interactions are confounded with the blocks (or with the replicates, in partial confounding), and the blocks form their own line of the ANOVA. The problems with data are included; the proofs, true/false items and design-only problems have no data and are left out.")
PS_CHAPTERS$ch9 <- list(key = "ch9", num = 9, label = "Fractional factorial problems", icon = "grid4",
  title = "Two-level fractional factorial designs (Montgomery, Chapter 8)",
  blurb = "Only a fraction of the 2^k runs is made, so every estimate stands for a set of aliased effects: the defining relation, the aliases and the resolution are shown, and with no replicate you choose which effects go into the error. The problems with data are included; the fold-over, augmentation and design-only problems have no data and are left out.")

# ---------- builders ----------
CF_LEV <- c("Low (−)", "High (+)")
cf_combo <- function(X, letters_ = LETTERS) apply(X, 1, function(r) if (all(r < 0)) "(1)" else tolower(paste(letters_[seq_along(r)][r > 0], collapse = "")))

# Blocks for a 2^k table `D` (from ps_twok): the runs of every replicate are split by the signs of the confounded effects
# (the effect's letters multiplied: block 1 holds the runs where every confounded contrast is −1, as in the book).
# `scheme` is a vector of effects (the same in every replicate) or a list with one vector per replicate.
ps_conf <- function(D, scheme, reps = NULL, rep_name = "Replicate") {
  L <- D$long; resp <- names(L)[ncol(L)]; fcols <- setdiff(names(L), c(rep_name, "Run order", resp)); hasrep <- rep_name %in% names(L)
  low <- vapply(fcols, function(cn) as.character(L[[cn]][1]), "")
  if (!is.null(reps) && hasrep) L <- L[as.character(L[[rep_name]]) %in% reps, , drop = FALSE]
  L <- L[, setdiff(names(L), "Run order"), drop = FALSE]
  X <- vapply(fcols, function(cn) ifelse(as.character(L[[cn]]) == low[[cn]], -1, 1), numeric(nrow(L))); X <- matrix(X, nrow = nrow(L))
  rv <- if (hasrep) as.character(L[[rep_name]]) else rep("1", nrow(L)); ur <- unique(rv)
  blk <- character(nrow(L)); one <- length(ur) == 1
  for (i in seq_along(ur)) {
    sc <- if (is.list(scheme)) (scheme[[ur[i]]] %||% scheme[[i]]) else scheme; ii <- which(rv == ur[i])
    S <- vapply(sc, function(e) apply(X[ii, match(strsplit(e, "")[[1]], LETTERS), drop = FALSE], 1, prod), numeric(length(ii))); S <- matrix(S, nrow = length(ii))
    key <- apply(S, 1, paste, collapse = ","); ks <- unique(key); ks <- ks[order(vapply(strsplit(ks, ","), function(z) sum((as.numeric(z) > 0) * 2^(rev(seq_along(z)) - 1)), 0))]
    blk[ii] <- if (one) paste("Block", match(key, ks)) else sprintf("Replicate %s, block %d", ur[i], match(key, ks))
  }
  long <- L[, setdiff(names(L), resp), drop = FALSE]; long$Block <- blk; long[[resp]] <- L[[resp]]
  o <- order(match(blk, unique(blk)))
  wide <- data.frame(Block = blk, stringsAsFactors = FALSE)
  if (hasrep && !one) wide[[rep_name]] <- rv
  wide$Run <- cf_combo(X); wide[[resp]] <- L[[resp]]
  list(long = long[o, , drop = FALSE], wide = wide[o, , drop = FALSE], levels = lapply(fcols, function(cn) c(low[[cn]], setdiff(unique(as.character(D$long[[cn]])), low[[cn]]))))
}
# The runs of a 2^k table that belong to a fraction: every word must have the product of its letters equal to `sign`.
ps_frac_sel <- function(D, words, sign = 1, reps = NULL, rep_name = "Replicate") {
  L <- D$long; resp <- names(L)[ncol(L)]; fcols <- setdiff(names(L), c(rep_name, "Run order", resp)); hasrep <- rep_name %in% names(L)
  low <- vapply(fcols, function(cn) as.character(L[[cn]][1]), "")
  if (!is.null(reps) && hasrep) L <- L[as.character(L[[rep_name]]) %in% reps, , drop = FALSE]
  X <- matrix(vapply(fcols, function(cn) ifelse(as.character(L[[cn]]) == low[[cn]], -1, 1), numeric(nrow(L))), nrow = nrow(L))
  sg <- rep(sign, length(words)); keep <- rep(TRUE, nrow(L))
  for (i in seq_along(words)) keep <- keep & (apply(X[, match(strsplit(words[i], "")[[1]], LETTERS), drop = FALSE], 1, prod) == sg[i])
  L <- L[keep, , drop = FALSE]; X <- X[keep, , drop = FALSE]
  rownames(L) <- NULL
  long <- L[, setdiff(names(L), c("Run order", if (hasrep && length(unique(L[[rep_name]])) == 1) rep_name)), drop = FALSE]
  wide <- data.frame(Run = cf_combo(X), stringsAsFactors = FALSE); for (cn in fcols) wide[[cn]] <- L[[cn]]
  for (cn in setdiff(names(long), fcols)) wide[[cn]] <- long[[cn]]
  list(long = long, wide = wide, levels = lapply(fcols, function(cn) c(low[[cn]], setdiff(unique(as.character(D$long[[cn]])), low[[cn]]))))
}
# A table of runs given by ±1 codes (rows) and the responses (a vector, or a matrix with the replicates across).
ps_frac_tab <- function(fn, levels, resp, codes, y, rep_name = "Replicate", run = NULL) {
  y <- as.matrix(y); k <- length(fn); nr <- nrow(codes); nrep <- ncol(y)
  lev <- vapply(seq_len(k), function(j) levels[[j]][(codes[, j] > 0) + 1], rep("", nr)); lev <- matrix(lev, nrow = nr)
  idx <- expand.grid(run = seq_len(nr), rep = seq_len(nrep))
  long <- as.data.frame(lev[idx$run, , drop = FALSE], stringsAsFactors = FALSE); names(long) <- fn
  if (nrep > 1) long[[rep_name]] <- idx$rep
  long[[resp]] <- y[cbind(idx$run, idx$rep)]
  wide <- data.frame(Run = if (is.null(run)) seq_len(nr) else run, stringsAsFactors = FALSE)
  for (j in seq_len(k)) wide[[fn[j]]] <- lev[, j]
  if (nrep > 1) for (r in seq_len(nrep)) wide[[paste(rep_name, r)]] <- format(y[, r]) else wide[[resp]] <- format(y[, 1])
  list(long = long, wide = wide, levels = levels)
}
# treatment combinations such as "abd" or "(1)" to ±1 codes
cf_codes <- function(tc, k) t(vapply(tc, function(s) { z <- rep(-1, k); if (s != "(1)") z[match(strsplit(s, "")[[1]], letters)] <- 1; z }, numeric(k)))
cf_fn <- function(D) { L <- D$long; setdiff(names(L), c("Replicate", "Run order", "Panelist", "Block", names(L)[ncol(L)])) }
# roles for a table: Factor A..E, the extra factors (F, G, H), the block column and the levels (low first)
cf_roles <- function(fn, resp, block = NULL, levels = NULL) {
  k <- length(fn); key <- c("treatment", "factorB", "factorC", "factorD", "factorE")
  r <- list(response = resp); for (i in seq_len(min(k, 5))) r[[key[i]]] <- fn[i]
  if (k > 5) r$extra <- fn[6:k]
  if (!is.null(block)) r$block <- block
  if (!is.null(levels)) { r$levels <- list(); for (i in seq_len(k)) r$levels[[if (i <= 5) key[i] else paste0("extra", i - 5)]] <- levels[[i]] }
  r
}
cf_labels <- function(resp, labs, unit = "", block = FALSE) { l <- L6(resp, labs[seq_len(min(5, length(labs)))], unit); if (length(labs) > 5) l$extra <- labs[-(1:5)]; if (block) l$block <- "block"; l }

Y828 <- matrix(c(0.0167, 0.0128, 0.0149, 0.0185, 0.0062, 0.0066, 0.0044, 0.0020, 0.0041, 0.0043, 0.0042, 0.0050, 0.0073, 0.0081, 0.0039, 0.0030, 0.0047, 0.0047, 0.0040, 0.0089, 0.0219, 0.0258, 0.0147, 0.0296, 0.0121, 0.0090, 0.0092, 0.0086, 0.0255, 0.0250, 0.0226, 0.0169, 0.0032, 0.0023, 0.0077, 0.0069, 0.0078, 0.0158, 0.0060, 0.0045, 0.0043, 0.0027, 0.0028, 0.0028, 0.0186, 0.0137, 0.0158, 0.0159, 0.0110, 0.0086, 0.0101, 0.0158, 0.0065, 0.0109, 0.0126, 0.0071, 0.0155, 0.0158, 0.0145, 0.0145, 0.0093, 0.0124, 0.0110, 0.0133), ncol = 4, byrow = TRUE)
C829 <- matrix(c(1, 1, -1, -1, -1, -1, 1, -1, 1, -1, -1, -1, -1, -1, 1, 1, -1, -1, -1, 1, -1, -1, 1, -1, -1, -1, -1, -1, -1, -1, 1, -1, 1, 1, 1, -1, -1, -1, 1, -1, -1, 1, 1, 1, -1, 1, 1, -1, 1, -1, -1, 1, -1, -1, -1, -1, -1, 1, -1, 1, -1, 1, -1, 1, 1, 1, -1, -1, 1, -1, 1, -1, 1, -1, 1, 1, -1, 1, -1, -1, 1, 1, 1, 1, 1, 1, -1, -1, 1, 1, 1, 1, 1, -1, -1, 1, -1, 1, -1, -1, -1, 1, -1, -1, -1, 1, 1, -1, 1, 1, 1, -1, 1, -1, -1, 1, 1, -1, -1, -1, 1, -1, -1, 1, 1, 1, -1, 1, 1, 1, -1, 1, 1, -1, -1, -1, 1, -1, -1, 1, 1, -1, 1, 1, 1, -1, -1, -1, -1, 1, -1, 1, 1, 1, 1, -1, -1, -1, -1, -1, 1, 1, 1, 1, 1, 1, -1, -1, 1, -1, 1, -1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, -1, 1, -1, 1, -1, 1, -1, 1, -1, -1), ncol = 6, byrow = TRUE)
Y829 <- c(4525.7, 4446, 4464.7, 4317.3, 4297, 4485.7, 4493.3, 4542.3, 4625.7, 4656, 4478.7, 4223.7, 4626.7, 4467, 4262, 4515.7, 4535, 4497.7, 4300.3, 4530.3, 4451, 4664.7, 4235, 4220.3, 4382.7, 4521.7, 4198.7, 4677.7, 4196.7, 4474.7, 4667.7, 4690.7)
C830 <- matrix(c(-1, -1, -1, -1, -1, -1, -1, -1, 1, -1, -1, -1, -1, 1, 1, 1, -1, 1, -1, -1, 1, -1, 1, 1, 1, 1, -1, -1, 1, 1, -1, -1, -1, -1, 1, -1, 1, 1, 1, -1, 1, -1, 1, -1, 1, -1, -1, 1, -1, 1, 1, -1, -1, 1, -1, 1, 1, 1, 1, -1, -1, -1, 1, -1, -1, -1, -1, 1, 1, 1, -1, 1, 1, -1, -1, 1, 1, -1, 1, -1, -1, 1, -1, 1, -1, 1, 1, -1, 1, 1, -1, 1, -1, -1, -1, 1, -1, -1, 1, 1, -1, -1, 1, 1, 1, -1, 1, 1, -1, 1, -1, -1, -1, 1, 1, 1, 1, -1, -1, -1, 1, 1, 1, 1, 1, 1, 1, 1), ncol = 8, byrow = TRUE)
Y830 <- c(9.6, 10.8, 12.6, 9.2, 9.0, 15.0, 5.0, 15.2, 2.2, 7.0, 8.8, 2.8, 4.6, 2.4, 9.2, 12.6)

TGC <- c("factorial", "2^k", "confounding", "blocks")
TGF <- c("factorial", "2^k", "fractional", "aliases")
cf_lv <- function(D) { L <- D$long; fn <- cf_fn(D); lapply(fn, function(cn) { a <- as.character(L[[cn]][1]); c(a, setdiff(unique(as.character(L[[cn]])), a)) }) }
# a confounded-design problem built from a Chapter 6 table
NOTE_F1 <- "A fraction of a 2^k design: every estimate stands for a set of aliased effects (shown in step 4 with the defining relation and the resolution). With one observation per run there is no pure error, so in step 4 you choose which effects go into the error (the plots show which ones stand out)."
cprob <- function(id, title, statement, parts, D, blocks, labs, resp_lab, unit = "", note = NULL, tags = character(0), source = NULL) {
  fn <- cf_fn(D); resp <- names(D$long)[ncol(D$long)]
  roles <- cf_roles(fn, resp, block = blocks, levels = D$levels %||% cf_lv(D))
  prob(id, 8, title, statement, parts, D, roles = roles, labels = cf_labels(resp_lab, labs, unit, block = TRUE), tags = c(TGC, tags), note = note, source = source %||% sprintf("Problem %s, Montgomery, Design and Analysis of Experiments, Chapter 7.", sub("[a-z]$", "", id)))
}
# a fractional-design problem
fprob <- function(id, title, statement, parts, D, labs, resp_lab, unit = "", note = NULL, tags = character(0), source = NULL, levels = NULL) {
  fn <- cf_fn(D); resp <- names(D$long)[ncol(D$long)]
  roles <- cf_roles(fn, resp, levels = levels %||% D$levels %||% cf_lv(D))
  prob(id, 9, title, statement, parts, D, roles = roles, labels = cf_labels(resp_lab, labs, unit), tags = c(TGF, tags), note = note, source = source %||% sprintf("Problem %s, Montgomery, Design and Analysis of Experiments, Chapter 8.", id))
}
NOTE_CF <- "The block column is part of the data: runs in the same block are run together. An effect confounded with the blocks cannot be estimated separately from them, so it is left out of the model and the blocks line carries its sum of squares."
NOTE_CF1 <- paste(NOTE_CF, "With one observation per combination there is no pure error: in step 4 you choose which of the remaining effects go into the error (the plots show which ones stand out).")
NOTE_PC <- "The effects are confounded in some replicates only (partial confounding): such an effect is estimated from the replicates where it is not confounded. The blocks line combines the replicates and the blocks within them."
CONFSTAT <- function(n, ref) sprintf("Consider the %s.", ref)
L65 <- c("cutting speed", "tool geometry", "cutting angle"); L611 <- paste("factor", LETTERS[1:4]); L630 <- c("aperture", "exposure time", "development time", "mask dimension", "etch time")
L643 <- paste("factor", LETTERS[1:5]); L644 <- c("glucose", "NH4NO3", "FeSO4", "MnSO4"); L642 <- c("acid strength", "reaction time", "amount of acid", "reaction temperature")
L646 <- c("apatite", "initial pH", "lead")

PROBLEMS_CH8 <- list(
  cprob("7.1", "Tool life: each replicate is a block of a production shift",
        "Consider the experiment described in Problem 6.5 (machine tool life: cutting speed, tool geometry and cutting angle, three replicates of a 2³ design).",
        "Analyze this experiment assuming that each replicate represents a block of a single production shift.", D65, "Replicate", L65, "tool life", "hours", tags = c("replicated")),
  cprob("7.2", "Router vibration: each replicate is a block",
        "Consider the experiment described in Problem 6.9 (router vibration: bit size and cutting speed, four replicates of a 2² design).",
        "Analyze this experiment assuming that each one of the four replicates represents a block.", D69, "Replicate", c("bit size", "cutting speed"), "vibration", tags = c("replicated")),
  cprob("7.3", "Alloy cracking: each replicate was run on one day",
        "Consider the alloy cracking experiment described in Problem 6.19. Suppose that only 16 runs could be made on a single day, so each replicate was treated as a block.",
        "Analyze the experiment and draw conclusions.", D619, "Replicate", c("pouring temperature", "titanium content", "heat treatment method", "grain refiner"), "crack length", tags = c("replicated")),
  cprob("7.4", "Tool life, replicate I: two blocks with ABC confounded",
        "Consider the data from the first replicate of Problem 6.5. Suppose that these observations could not all be run using the same bar stock. Set up a design to run these observations in two blocks of four observations each with ABC confounded.",
        "Analyze the data.", ps_conf(D65, "ABC", "I"), "Block", L65, "tool life", "hours", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.5", "Chemical yield, replicate I: two blocks with ABCD confounded",
        "Consider the data from the first replicate of Problem 6.11. Construct a design with two blocks of eight observations each with ABCD confounded.",
        "Analyze the data.", ps_conf(D611, "ABCD", "I"), "Block", L611, "yield", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.6", "Chemical yield, replicate I: four blocks with ABD and ABC confounded",
        "Repeat Problem 7.5 (the first replicate of Problem 6.11) assuming that four blocks are required. Confound ABD and ABC (and consequently CD) with blocks.",
        "Analyze the data.", ps_conf(D611, c("ABD", "ABC"), "I"), "Block", L611, "yield", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.7", "Semiconductor yield: two blocks with ABCDE confounded",
        "Using the data from the 2⁵ design in Problem 6.30, construct and analyze a design in two blocks with ABCDE confounded with blocks.",
        "Construct and analyze the design.", ps_conf(D630, "ABCDE"), "Block", L630, "yield", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.8", "Semiconductor yield: four blocks (ADE and BCE confounded)",
        "Repeat Problem 7.7 assuming that four blocks are necessary. Suggest a reasonable confounding scheme.",
        "Suggest a confounding scheme and analyze the design.", ps_conf(D630, c("ADE", "BCE")), "Block", L630, "yield",
        note = paste(NOTE_CF1, "The scheme used here confounds ADE and BCE (and so ABCD) with blocks, so no main effect or two-factor interaction is lost."), tags = c("no replicate")),
  cprob("7.9", "Semiconductor yield: four blocks with ACDE and BCD confounded",
        "Consider the data from the 2⁵ design in Problem 6.30. Suppose that it was necessary to run this design in four blocks with ACDE and BCD (and consequently ABE) confounded.",
        "Analyze the data from this design.", ps_conf(D630, c("ACDE", "BCD")), "Block", L630, "yield", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.10", "Fill height deviation: each replicate was run on a separate day",
        "Consider the fill height deviation experiment in Problem 6.24. Suppose that each replicate was run on a separate day.",
        "Analyze the data assuming that days are blocks.", D624, "Replicate", c("carbonation", "pressure", "line speed"), "fill height deviation", tags = c("replicated")),
  cprob("7.11", "Fill height deviation: ABC confounded in replicate I, AC in replicate II",
        "Consider the fill height deviation experiment in Problem 6.24. Suppose that only four runs could be made on each shift. Set up a design with ABC confounded in replicate I and AC confounded in replicate II.",
        "Analyze the data and comment on your findings.", ps_conf(D624, list(I = "ABC", II = "AC")), "Block", c("carbonation", "pressure", "line speed"), "fill height deviation",
        note = NOTE_PC, tags = c("replicated", "partial")),
  cprob("7.12", "Putting experiment: each replicate is a block",
        "Consider the putting experiment in Problem 6.25.", "Analyze the data considering each replicate as a block.", D625, "Replicate",
        c("length of putt", "type of putter", "break of putt", "slope of putt"), "distance from cup", tags = c("replicated")),
  cprob("7.13", "Laser experiment: two blocks with ABCD confounded",
        "Using the data from the 2⁴ design in Problem 6.26, construct and analyze a design in two blocks with ABCD confounded with blocks.",
        "Construct and analyze the design.", ps_conf(D626, "ABCD"), "Block", c("laser power", "pulse frequency", "cell size", "writing speed"), "UEC", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.14", "Direct mail: each group of customers in a different part of the country",
        "Consider the direct mail experiment in Problem 6.28. Suppose that each group of customers is in a different part of the country.",
        "Suggest an appropriate analysis for the experiment.", D628, "Replicate", c("class of mail", "type of brochure", "price"), "orders", tags = c("replicated")),
  cprob("7.15", "Isatin yield: two blocks with ABCD confounded",
        "Consider the isatin yield experiment in Problem 6.42. Set up the 2⁴ experiment in this problem in two blocks with ABCD confounded.",
        c("Analyze the data from this design.", "Is the block effect large?"), ps_conf(D642, "ABCD"), "Block", L642, "yield", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.16", "2⁵ design (Problem 6.43) in four blocks of eight runs",
        "The experiment in Problem 6.43 is a 2⁵ factorial. Suppose that this design had been run in four blocks of eight runs each.",
        c("(a) Recommend a blocking scheme and set up the design.", "(b) Analyze the data from this blocked design. Is blocking important?"),
        ps_conf(D643, c("ABC", "CDE")), "Block", L643, "y", note = paste(NOTE_CF1, "The scheme used here confounds ABC and CDE (and so ABDE) with blocks."), tags = c("no replicate")),
  cprob("7.17", "2⁵ design (Problem 6.43) in two blocks",
        "Repeat Problem 7.16 using a design in two blocks.", c("(a) Recommend a blocking scheme and set up the design.", "(b) Analyze the data from this blocked design. Is blocking important?"),
        ps_conf(D643, "ABCDE"), "Block", L643, "y", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.18", "Surfactin production: two blocks with ABCD confounded",
        "The design in Problem 6.44 is a 2⁴ factorial. Set up this experiment in two blocks with ABCD confounded.",
        c("Analyze the data from this design.", "Is the block effect large?"), ps_conf(D644, "ABCD"), "Block", L644, "surfactin", note = NOTE_CF1, tags = c("no replicate")),
  cprob("7.24", "Tool life: ABC in replicate I, AB in replicate II, BC in replicate III",
        "Suppose that in Problem 6.5 we had confounded ABC in replicate I, AB in replicate II, and BC in replicate III.",
        "Calculate the factor effect estimates. Construct the analysis of variance table.", ps_conf(D65, list(I = "ABC", II = "AB", III = "BC")), "Block", L65, "tool life", "hours", note = NOTE_PC, tags = c("replicated", "partial")),
  cprob("7.25", "Tool life: ABC confounded with blocks in each replicate",
        "Repeat the analysis of Problem 6.5 assuming that ABC was confounded with blocks in each replicate.",
        "Analyze the data.", ps_conf(D65, "ABC"), "Block", L65, "tool life", "hours", note = NOTE_CF, tags = c("replicated", "complete")),
  cprob("7.26", "Chemical yield: ABCD confounded in replicate I and ABC in replicate II",
        "Suppose that in Problem 6.11 ABCD was confounded in replicate I and ABC was confounded in replicate II.",
        "Perform the statistical analysis of this design.", ps_conf(D611, list(I = "ABCD", II = "ABC")), "Block", L611, "yield", note = NOTE_PC, tags = c("replicated", "partial")),
  cprob("7.33", "2⁵ design (Problem 6.51) in two blocks with ABCDE confounded",
        "Consider the full 2⁵ factorial design in Problem 6.51. Suppose that this experiment had been run in two blocks with ABCDE confounded with the blocks.",
        "Set up the blocked design and perform the analysis. Compare your results with the results obtained for the completely randomized design in Problem 6.51.", ps_conf(D643, "ABCDE"), "Block", L643, "y", note = NOTE_CF1, tags = c("no replicate"))
)
PROBLEMS_CH8 <- c(PROBLEMS_CH8, lapply(list(list("a", D646FPB, "lead", "fishbone"), list("b", D646FPH, "pH", "fishbone"), list("c", D646HPB, "lead", "hydroxyapatite"), list("d", D646HPH, "pH", "hydroxyapatite")), function(z)
  cprob(paste0("7.19", z[[1]]), sprintf("Apatite (Problem 6.46): %s response, %s, each replicate a block", z[[3]], z[[4]]),
        "The design in Problem 6.46 is a 2³ factorial replicated twice (the amount of apatite, the initial pH and the lead concentration). Suppose that each replicate was a block.",
        c("Analyze the blocked design.", "Are the results comparable to those from Problem 6.46? Is the block effect large?"), z[[2]], "Replicate", L646, z[[3]], tags = c("replicated"))))

# ---------- fractional factorials ----------
F2 <- function(...) c(...)
L65f <- L611
# 8.9: 2^(5-1), I = ABCDE (Snee)
tc89 <- c("e", "a", "b", "abe", "c", "ace", "bce", "abc", "d", "ade", "bde", "abd", "cde", "acd", "bcd", "abcde")
y89 <- c(-0.63, 2.51, -2.68, 1.66, 2.06, 1.22, -2.09, 1.93, 6.79, 5.47, 3.45, 5.68, 5.22, 4.38, 4.30, 4.05)
D89 <- ps_frac_tab(c("A: solvent/reactant", "B: catalyst/reactant", "C: temperature", "D: reactant purity", "E: reactant pH"), rep(list(CF_LEV), 5), "Color", cf_codes(tc89, 5), y89)
# 8.10: leaf springs, 2^(5-1) with three replicates
C810 <- matrix(c(-1,-1,-1,-1,-1, 1,-1,-1,1,-1, -1,1,-1,1,-1, 1,1,-1,-1,-1, -1,-1,1,1,-1, 1,-1,1,-1,-1, -1,1,1,-1,-1, 1,1,1,1,-1,
                 -1,-1,-1,-1,1, 1,-1,-1,1,1, -1,1,-1,1,1, 1,1,-1,-1,1, -1,-1,1,1,1, 1,-1,1,-1,1, -1,1,1,-1,1, 1,1,1,1,1), ncol = 5, byrow = TRUE)
Y810 <- matrix(c(7.78,7.78,7.81, 8.15,8.18,7.88, 7.50,7.56,7.50, 7.59,7.56,7.75, 7.54,8.00,7.88, 7.69,8.09,8.06, 7.56,7.52,7.44, 7.56,7.81,7.69,
                 7.50,7.25,7.12, 7.88,7.88,7.44, 7.50,7.56,7.50, 7.63,7.75,7.56, 7.32,7.44,7.44, 7.56,7.69,7.62, 7.18,7.18,7.25, 7.81,7.50,7.59), ncol = 3, byrow = TRUE)
D810 <- ps_frac_tab(c("A: furnace temperature", "B: heating time", "C: transfer time", "D: hold down time", "E: quench oil temperature"), rep(list(CF_LEV), 5), "Free height", C810, Y810)
# 8.11: 2^(5-2), I = ACE = BDE
D811 <- ps_frac_tab(c("A: condensation temperature", "B: amount of material 1", "C: solvent volume", "D: condensation time", "E: amount of material 2"), rep(list(CF_LEV), 5), "Yield",
                    cf_codes(c("e", "ad", "cd", "bde", "ab", "bc", "ace", "abcde"), 5), c(23.2, 16.9, 23.8, 16.8, 15.5, 16.2, 23.4, 18.1))
# 8.23: 2^(5-2), I = ABD = BCE
D823 <- ps_frac_tab(c("A: order quantity", "B: reorder point", "C: setup cost", "D: backorder cost", "E: carrying cost rate"), rep(list(CF_LEV), 5), "Average annual cost",
                    cf_codes(c("de", "ae", "b", "abd", "cd", "ac", "bce", "abcde"), 5), c(95, 134, 158, 190, 92, 187, 155, 185))
# 8.27: 2^(6-3) with three replicates
D827 <- ps_frac_tab(c("A: pitch/fines ratio", "B: packing material type", "C: packing material temperature", "D: flue location", "E: pit temperature", "F: delay time before packing"),
                    list(c("0.45", "0.55"), c("1", "2"), c("Ambient", "325 °C"), c("Inside", "Outside"), c("Ambient", "195 °C"), c("Zero", "24 hours")), "Weight",
                    cf_codes(c("abd", "abcdef", "be", "af", "def", "cd", "ace", "bcf"), 6),
                    matrix(c(984, 826, 936, 1275, 976, 1457, 1217, 1201, 890, 1474, 1164, 1541, 1320, 1156, 913, 765, 705, 821, 1338, 1254, 1294, 1325, 1299, 1253), ncol = 3, byrow = TRUE),
                    run = 1:8)
# 8.28: 2^(6-2), camber, four replicates
C828 <- cbind(rep(c(-1, 1), 8), rep(rep(c(-1, -1, 1, 1), 2), 2), rep(rep(c(-1, -1, -1, -1, 1, 1, 1, 1), 1), 2), rep(c(-1, 1), each = 8),
              c(-1, 1, 1, -1, 1, -1, -1, 1, -1, 1, 1, -1, 1, -1, -1, 1) * -1 * -1, c(-1, 1, -1, 1, 1, -1, 1, -1, 1, -1, 1, -1, -1, 1, -1, 1))
C828[, 5] <- ifelse(c(17.5, 29, 29, 17.5, 29, 17.5, 17.5, 29, 17.5, 29, 29, 17.5, 29, 17.5, 17.5, 29) > 20, 1, -1)
C828[, 6] <- ifelse(c(20, 26, 20, 26, 26, 20, 26, 20, 26, 20, 26, 20, 20, 26, 20, 26) > 23, 1, -1)
D828 <- ps_frac_tab(c("A: lamination temperature (°C)", "B: lamination time (sec)", "C: lamination pressure (tn)", "D: firing temperature (°C)", "E: firing cycle time (h)", "F: firing dew point (°C)"),
                    list(c("55", "75"), c("10", "25"), c("5", "10"), c("1580", "1620"), c("17.5", "29"), c("20", "26")), "Camber", C828, Y828)
# 8.29: spin coater, 2^(6-1), 32 runs (the average of the three readings)
D829 <- ps_frac_tab(c("A: volume of resist (cc)", "B: resist batch", "C: time of spin (sec)", "D: final spin speed (rpm)", "E: acceleration rate", "F: exhaust pressure"),
                    list(c("3", "5"), c("Batch 1", "Batch 2"), c("14", "6"), c("7350", "6650"), c("5", "20"), c("Cover off", "Cover on")), "Resist thickness", C829, Y829, run = 1:32)
# 8.30: winemaking, 2^(8-4), average rank
D830 <- ps_frac_tab(c("A: Pinot Noir clone", "B: oak type", "C: age of barrel", "D: yeast/skin contact", "E: stems", "F: barrel toast", "G: whole cluster", "H: fermentation temperature"),
                    list(c("Pommard", "Wadenswil"), c("Allier", "Troncais"), c("Old", "New"), c("Champagne", "Montrachet"), c("None", "All"), c("Light", "Medium"), c("None", "10%"), c("Low (75 °F max)", "High (92 °F max)")),
                    "Average rank", C830, Y830, run = 1:16)

PROBLEMS_CH9 <- list(
  fprob("8.1", "Chemical yield (Problem 6.11): a one-half fraction",
        "Suppose that in the chemical process development experiment described in Problem 6.11, it was only possible to run a one-half fraction of the 2⁴ design.",
        "Construct the design and perform the statistical analysis, using the data from replicate I.", ps_frac_sel(D611, "ABCD", 1, "I"), L611, "yield", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.2", "Alloy cracking (Problem 6.19): a one-half fraction",
        "Suppose that in Problem 6.19, only a one-half fraction of the 2⁴ design could be run.",
        "Construct the design and perform the analysis, using the data from replicate I.", ps_frac_sel(D619, "ABCD", 1, "I"), c("pouring temperature", "titanium content", "heat treatment method", "grain refiner"), "crack length", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.4", "Semiconductor yield (Problem 6.30): a 2⁵⁻² design",
        "Problem 6.30 describes a process improvement study in the manufacturing process of an integrated circuit. Suppose that only eight runs could be made in this process.",
        "Set up an appropriate 2⁵⁻² design (here D = AB and E = AC, so I = ABD = ACE = BCDE) and find the alias structure. Use the appropriate observations from the full factorial as the observations in this design and estimate the factor effects. What conclusions can you draw?",
        ps_frac_sel(D630, c("ABD", "ACE")), L630, "yield", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.9", "Color of a chemical product: a 2⁵⁻¹ design with I = ABCDE (Snee)",
        "R. D. Snee describes an experiment in which a 2⁵⁻¹ design with I = ABCDE was used to investigate the effects of five factors on the color of a chemical product. The factors are A = solvent/reactant, B = catalyst/reactant, C = temperature, D = reactant purity, and E = reactant pH.",
        c("(a) Prepare a normal probability plot of the effects. Which effects seem active?", "(b) Calculate the residuals. Construct a normal probability plot of the residuals and plot the residuals versus the fitted values. Comment on the plots.",
          "(c) If any factors are negligible, collapse the 2⁵⁻¹ design into a full factorial in the active factors. Comment on the resulting design, and interpret the results."),
        D89, paste("factor", LETTERS[1:5]), "color", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.10", "Leaf springs: a replicated 2⁵⁻¹ design",
        "An article by J. J. Pignatiello Jr. and J. S. Ramberg in the Journal of Quality Technology (Vol. 17, 1985) describes the use of a replicated fractional factorial to investigate the effect of five factors on the free height of leaf springs used in an automotive application. The factors are A = furnace temperature, B = heating time, C = transfer time, D = hold down time, and E = quench oil temperature. The data are shown in Table P8.1.",
        c("(a) Write out the alias structure for this design. What is the resolution of this design?", "(b) Analyze the data. What factors influence the mean free height?",
          "(c) Calculate the range and standard deviation of the free height for each run. Is there any indication that any of these factors affects variability in the free height?", "(d) Analyze the residuals from this experiment, and comment on your findings.",
          "(e) Is this the best possible design for five factors in 16 runs? Specifically, can you find a fractional design for five factors in 16 runs with a higher resolution than this one?"),
        D810, c("furnace temperature", "heating time", "transfer time", "hold down time", "quench oil temperature"), "free height", tags = c("replicated")),
  fprob("8.11", "Condensation yield: a 2⁵⁻² design (I = ACE and I = BDE)",
        "An article in Industrial and Engineering Chemistry (“More on Planning Experiments to Increase Research Efficiency,” 1970) uses a 2⁵⁻² design to investigate the effect of A = condensation temperature, B = amount of material 1, C = solvent volume, D = condensation time, and E = amount of material 2 on yield.",
        c("(a) Verify that the design generators used were I = ACE and I = BDE.", "(b) Write down the complete defining relation and the aliases for this design.", "(c) Estimate the main effects.",
          "(d) Prepare an analysis of variance table. Verify that the AB and AD interactions are available to use as error.", "(e) Plot the residuals versus the fitted values. Also construct a normal probability plot of the residuals. Comment on the results."),
        D811, c("condensation temperature", "material 1", "solvent volume", "condensation time", "material 2"), "yield", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.15", "Problem 6.32 as a 2⁴⁻¹ design with I = ABCD",
        "Analyze the data in Problem 6.32 as if it came from a 2⁴⁻¹ (resolution IV) design with I = ABCD.",
        "Analyze the data. Project the design into a full factorial in the subset of the original four factors that appear to be significant.", ps_frac_sel(D632, "ABCD", 1), c("time", "concentration", "pressure", "temperature"), "yield", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.16", "Problem 6.32 as a 2⁴⁻¹ design with I = −ABCD",
        "Repeat Problem 8.15 using I = −ABCD.", "Does the use of the alternate fraction change your interpretation of the data?", ps_frac_sel(D632, "ABCD", -1), c("time", "concentration", "pressure", "temperature"), "yield", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.23", "Inventory simulation: a 2⁵⁻² design with I = ABD and I = BCE",
        "An industrial engineer is conducting an experiment using a Monte Carlo simulation model of an inventory system. The independent variables in her model are the order quantity (A), the reorder point (B), the setup cost (C), the backorder cost (D), and the carrying cost rate (E). The response variable is average annual cost. To conserve computer time, she decides to investigate these factors using a 2⁵⁻² design with I = ABD and I = BCE. The results she obtains are de = 95, ae = 134, b = 158, abd = 190, cd = 92, ac = 187, bce = 155, and abcde = 185.",
        c("(a) Verify that the treatment combinations given are correct. Estimate the effects, assuming three-factor and higher interactions are negligible."), D823,
        c("order quantity", "reorder point", "setup cost", "backorder cost", "carrying cost rate"), "average annual cost", note = paste(NOTE_F1, "Parts (b) and (c) of the book add a second and a third fraction; only the first eight runs are included here."), tags = c("no replicate")),
  fprob("8.27", "Carbon anodes: a replicated 2⁶⁻³ design",
        "Carbon anodes used in a smelting process are baked in a ring furnace. An experiment is run in the furnace to determine which factors influence the weight of packing material that is stuck to the anodes after baking. Six variables are of interest, each at two levels: A = pitch/fines ratio (0.45, 0.55), B = packing material type (1, 2), C = packing material temperature (ambient, 325 °C), D = flue location (inside, outside), E = pit temperature (ambient, 195 °C), and F = delay time before packing (zero, 24 hours). A 2⁶⁻³ design is run, and three replicates are obtained at each of the design points. The weight of packing material stuck to the anodes is measured in grams. We wish to minimize the amount of stuck packing material.",
        c("(a) Verify that the eight runs correspond to a 2⁶⁻³ resolution III design. What is the alias structure?", "(b) Use the average weight as a response. What factors appear to be influential?", "(c) Use the range of the weights as a response. What factors appear to be influential?", "(d) What recommendations would you make to the process engineers?"),
        D827, c("pitch/fines ratio", "packing material type", "packing material temperature", "flue location", "pit temperature", "delay time"), "weight", "g", tags = c("replicated")),
  fprob("8.28", "Substrate camber: a 2⁶⁻² design in 16 runs",
        "A 16-run experiment was performed in a semiconductor manufacturing plant to study the effects of six factors on the curvature or camber of the substrate devices produced. The six variables and their levels are shown in Table P8.2; each run was replicated four times (Table P8.3).",
        c("(a) What type of design did the experimenters use?", "(b) What are the alias relationships in this design?", "(c) Do any of the process variables affect average camber?", "(d) Do any of the process variables affect the variability in camber measurements?", "(e) If it is important to reduce camber as much as possible, what recommendations would you make?"),
        D828, c("lamination temperature", "lamination time", "lamination pressure", "firing temperature", "firing cycle time", "firing dew point"), "camber", "in./in.", tags = c("replicated")),
  fprob("8.29", "Spin coater: a 2⁶⁻¹ design",
        "A spin coater is used to apply photoresist to a bare silicon wafer. The average coating thickness and the variability in the coating thickness have an important impact on downstream manufacturing steps. Six variables are used in the experiment (volume of resist, batch, time of spin, final spin speed, acceleration rate and exhaust pressure). The experimenter decides to use a 2⁶⁻¹ design and to make three readings on resist thickness on each test wafer. The data are shown in Table P8.4 (the average of the three readings is analysed here).",
        c("(a) Verify that this is a 2⁶⁻¹ design. Discuss the alias relationships in this design.", "(b) What factors appear to affect average resist thickness?", "(c) Because the volume of resist applied has little effect on average thickness, does this have any important practical implications for the process engineers?",
          "(d) Project this design into a smaller design involving only the significant factors. Graphically display the results. Does this aid in interpretation?", "(f) Where would you recommend that the engineers run the process?"),
        D829, c("volume of resist", "resist batch", "time of spin", "final spin speed", "acceleration rate", "exhaust pressure"), "resist thickness", note = NOTE_F1, tags = c("no replicate")),
  fprob("8.30", "Winemaking: a 2⁸⁻⁴ design (Pinot Noir)",
        "Harry Peterson-Nedry owns a vineyard and winery in Newberg, Oregon. This problem describes the experiment conducted for the 1985 Pinot Noir. Eight variables were studied in a 2⁸⁻⁴ resolution IV design with 16 runs. The wine was taste-tested by a panel of experts; each expert ranked the 16 samples of wine, with rank 1 being the best. The design and the panel results are in Table P8.6 (the average rank y is analysed here).",
        c("(a) What are the alias relationships in the design selected by Harry?", "(b) Use the average ranks (y) as a response variable. Analyze the data and draw conclusions. You will find it helpful to examine a normal probability plot of the effect estimates."),
        D830, paste("factor", LETTERS[1:8]), "average rank", note = NOTE_F1, tags = c("no replicate"))
)
PROBLEMS_CH9 <- c(PROBLEMS_CH9, lapply(list(list("8.31", D642, L642, "yield", "ABCD", 1, "Consider the isatin yield data from the experiment described in Problem 6.42. The original experiment was a 2⁴ full factorial. Suppose that the original experimenters could only afford eight runs. Set up the 2⁴⁻¹ fractional factorial design with I = ABCD and select the responses for the runs from the full factorial data in Problem 6.42.",
                                                 c("Analyze the data and draw conclusions.", "Compare your findings with those from the full factorial in Problem 6.42."), "Isatin yield: a 2⁴⁻¹ design"),
                                            list("8.32", D643, L643, "y", "ABCDE", 1, "Consider the 2⁵ factorial in Problem 6.43. Suppose that the experimenters could only afford 16 runs. Set up the 2⁵⁻¹ fractional factorial design with I = ABCDE and select the responses for the runs from the full factorial data in Problem 6.43.",
                                                 c("(a) Analyze the data and draw conclusions.", "(b) Compare your findings with those from the full factorial in Problem 6.43."), "Problem 6.43: a 2⁵⁻¹ design"),
                                            list("8.33", D644, L644, "surfactin", "ABCD", 1, "Consider the 2⁴ factorial experiment for surfactin production in Problem 6.44. Suppose that the experimenters could only afford eight runs. Set up the 2⁴⁻¹ fractional factorial design with I = ABCD and select the responses for the runs from the full factorial data in Problem 6.44.",
                                                 c("(a) Analyze the data and draw conclusions.", "(b) Compare your findings with those from the full factorial in Problem 6.44."), "Surfactin production: a 2⁴⁻¹ design")),
  function(z) fprob(z[[1]], z[[9]], z[[7]], z[[8]], ps_frac_sel(z[[2]], z[[5]], z[[6]]), z[[3]], z[[4]], note = NOTE_F1, tags = c("no replicate"))))

PROBLEMS <- c(PROBLEMS, PROBLEMS_CH8, PROBLEMS_CH9)
names(PROBLEMS) <- vapply(PROBLEMS, `[[`, "", "id")
