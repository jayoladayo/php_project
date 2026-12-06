# Problem Sets: confounded 2^k designs (Montgomery, Chapter 7) and fractional factorial 2^(k-p) designs (Chapter 8).
# Plain R with no Shiny, so it can be tested on its own.
#
# Confounded design: a 2^k in blocks too small to hold every run. A block column (one label per block, unique across the
# replicates) tells which runs share a block. An effect whose -1/+1 column is constant inside every block is confounded
# with the blocks and cannot be estimated (it is left out of the model). An effect confounded in some replicates only
# (partial confounding) is estimated from the other replicates.
# Fractional factorial: only 2^(k-p) of the 2^k runs were made. The runs form a full 2^(k-p) design in k-p "basic"
# factors; the other p factors are generated from them (D = ABC ...). Every estimable effect stands for a set of aliases.

# -1/+1 columns of the factors in `f` (the second level is +1)
ps_code_matrix <- function(d, f) { m <- vapply(f, function(r) ifelse(as.integer(d[[r]]) == 2L, 1, -1), numeric(nrow(d))); matrix(m, nrow = nrow(d), dimnames = list(NULL, f)) }

# a word as a set of letter positions, e.g. "ABD" -> c(1, 2, 4); and back
ps_word <- function(ix) paste(LETTERS[sort(ix)], collapse = "")
ps_word_ix <- function(w) match(strsplit(w, "")[[1]], LETTERS)
ps_wcol <- function(U, ix) if (length(ix) == 1) U[, ix] else apply(U[, ix, drop = FALSE], 1, prod)

# ---------------------------------------------------------------- fractional factorial
ps_frac_prepare <- function(st) {
  rf <- st$ffacs; ef <- st$extra %||% character(0); allf <- c(rf, ef); kk <- length(allf)
  if (length(rf) < 3 || kk < 3 || any(c("block", "row", "column", "greek") %in% st$facs) || length(st$wp %||% character(0))) return(st)
  if (!all(vapply(allf, function(r) nlevels(st$d[[r]]) == 2, TRUE))) return(st)
  X <- ps_code_matrix(st$d, allf); key <- apply(X, 1, paste, collapse = ","); U <- X[!duplicated(key), , drop = FALSE]; nU <- nrow(U)
  if (nU >= 2^kk) return(st)
  m <- log2(nU); if (m != round(m) || m < 2 || !all(table(key) == length(key) / nU)) return(st)
  m <- as.integer(m); basic <- NULL
  for (cb in utils::combn(seq_along(rf), m, simplify = FALSE)) if (nrow(unique(U[, cb, drop = FALSE])) == nU) { basic <- cb; break }
  if (is.null(basic)) return(st)
  gen <- list()   # one word per generated factor: sign and letters (original positions), I = sign * word
  for (j in setdiff(seq_len(kk), basic)) {
    hit <- NULL
    for (len in seq_along(basic)) for (cb in utils::combn(basic, len, simplify = FALSE)) {
      cl <- ps_wcol(U, cb); for (sg in c(1, -1)) if (is.null(hit) && all(U[, j] == sg * cl)) hit <- list(j = j, from = cb, sign = sg)
    }
    if (is.null(hit)) return(st)
    gen[[length(gen) + 1]] <- hit
  }
  # the defining contrast subgroup: every product of the generator words (I = sign * word)
  gw <- lapply(gen, function(g) { v <- integer(kk); v[c(g$from, g$j)] <- 1L; list(v = v, s = g$sign) })
  grid <- as.matrix(expand.grid(rep(list(0:1), length(gw)))); defw <- list()
  for (r in seq_len(nrow(grid))) { if (!any(grid[r, ] == 1)) next
    v <- Reduce(`+`, lapply(which(grid[r, ] == 1), function(i) gw[[i]]$v)) %% 2; s <- prod(vapply(which(grid[r, ] == 1), function(i) gw[[i]]$s, 0))
    defw[[length(defw) + 1]] <- list(word = ps_word(which(v == 1)), sign = s, len = sum(v)) }
  defw <- defw[order(vapply(defw, `[[`, 0, "len"), vapply(defw, `[[`, "", "word"))]
  res <- min(vapply(defw, `[[`, 0, "len"))
  # alias sets over the effects of all k factors
  words <- unlist(lapply(seq_len(kk), function(len) utils::combn(kk, len, simplify = FALSE)), recursive = FALSE)
  cols <- vapply(words, function(ix) ps_wcol(U, ix), numeric(nU))
  sig <- vapply(seq_along(words), function(i) { cl <- cols[, i]; if (cl[which(cl != 0)[1]] < 0) cl <- -cl; paste(cl, collapse = ",") }, "")
  sets <- list()
  for (g in unique(sig)) {
    ii <- which(sig == g); ord <- order(lengths(words[ii]), vapply(words[ii], ps_word, "")); ii <- ii[ord]
    lead <- cols[, ii[1]]
    sets[[length(sets) + 1]] <- list(words = vapply(words[ii], ps_word, ""), signs = vapply(ii, function(i) as.numeric(sum(cols[, i] * lead) / nU), 0))
  }
  # engine code (letters of the basic factors by position) -> the alias set that holds that effect
  ebasic <- unlist(lapply(seq_along(basic), function(len) utils::combn(seq_along(basic), len, simplify = FALSE)), recursive = FALSE)
  map <- lapply(ebasic, function(pos) { w <- ps_word(basic[pos]); for (i in seq_along(sets)) if (w %in% sets[[i]]$words) return(list(code = ps_word(pos), set = i)); NULL })
  names(map) <- vapply(map, `[[`, "", "code")
  lab <- function(s) { keep <- c(TRUE, nchar(s$words[-1]) <= 3); w <- s$words[keep]; sg <- s$signs[keep]   # the aliases of up to three letters are shown
    paste0(w[1], paste0(ifelse(sg[-1] < 0, " − ", " + "), w[-1], collapse = "")) }
  st$frac <- list(k = kk, m = m, p = kk - m, runs = nU, basic = basic, factors = allf, gen = gen, defining = defw, resolution = res, sets = sets, map = map,
                  set_labels = vapply(sets, lab, ""), leader = vapply(map, function(m) sets[[m$set]]$words[1], ""))
  st$ffacs <- rf[basic]
  st
}
ps_frac_roman <- function(n) c("III", "IV", "V", "VI", "VII", "VIII", "IX", "X")[max(1, n - 2)]
ps_frac_label <- function(st, code) { fr <- st$frac; fr$set_labels[fr$map[[code]]$set] }
# the codes of the effects of the design, in textbook order: the leader of each alias set for a fraction, else A, B, ..., AB, ...
ps_fact_codes_st <- function(st) { cd <- ps_fact_codes(length(st$ffacs)); if (is.null(st$frac)) cd else unname(st$frac$leader[cd]) }
# "2^(5-2)"
ps_frac_name <- function(st) sprintf("2^(%d-%d)", st$frac$k, st$frac$p)
# the generators as text: D = AB, E = AC
ps_frac_gens <- function(st) { fr <- st$frac; vapply(fr$gen, function(g) sprintf("%s = %s%s", LETTERS[g$j], if (g$sign < 0) "−" else "", ps_word(g$from)), "") }
ps_frac_defrel <- function(st) { fr <- st$frac; paste("I =", paste(vapply(fr$defining, function(w) paste0(if (w$sign < 0) "−" else "", w$word), ""), collapse = " = ")) }
# the aliases of the main effects and the two-factor interactions, as a table
ps_frac_alias_table <- function(st, maxlen = 2) {
  fr <- st$frac; rows <- Filter(function(i) nchar(fr$sets[[i]]$words[1]) <= maxlen, seq_along(fr$sets))
  data.frame(`Estimable effect` = vapply(rows, function(i) fr$set_labels[i], ""), Letters = vapply(rows, function(i) nchar(fr$sets[[i]]$words[1]), 0L), check.names = FALSE)[, 1, drop = FALSE]
}

# ---------------------------------------------------------------- confounded designs
# the treatment combinations (1), a, ab, ... that sit in one block
ps_conf_combos <- function(st, b) { d <- st$d; X <- ps_code_matrix(d, st$ffacs); cb <- cf_combo_codes(X[d$block == b, , drop = FALSE]); cb }
cf_combo_codes <- function(X) apply(X, 1, function(r) if (all(r < 0)) "(1)" else tolower(paste(LETTERS[seq_along(r)][r > 0], collapse = "")))
# Called when the factors are 2-level and the blocks are incomplete (a block does not hold every combination).
ps_conf_prepare <- function(st) {
  f <- st$ffacs; k <- length(f)
  if (!("block" %in% st$facs) || k < 2 || length(st$wp %||% character(0)) || any(c("row", "column", "greek") %in% st$facs)) return(st)
  d <- st$d; if (!all(vapply(f, function(r) nlevels(d[[r]]) == 2, TRUE))) return(st)
  cell <- do.call(table, c(unname(as.list(d[f])), list(d$block))); if (all(cell >= 1)) return(st)   # complete blocks: an ordinary factorial in blocks
  if (any(rowSums(cell > 1) > 0) && FALSE) return(st)
  X <- ps_code_matrix(d, f)
  for (j in seq_len(k)) st$d[[paste0(".", LETTERS[j])]] <- X[, j]
  codes <- ps_fact_codes(k)
  B <- stats::model.matrix(~ block, d)
  isconf <- vapply(codes, function(cd) { cl <- ps_wcol(X, ps_word_ix(cd)); r <- cl - B %*% solve(crossprod(B), crossprod(B, cl)); sum(r^2) < 1e-8 * length(cl) }, TRUE)
  st$conf <- TRUE; st$conf_codes <- codes[isconf]; st$cpool <- TRUE
  nb <- nlevels(d$block); tested <- setdiff(codes, st$conf_codes)
  Xm <- stats::model.matrix(stats::as.formula(paste("y ~ block +", paste(paste0(".", sapply(tested, function(cd) paste(strsplit(cd, "")[[1]], collapse = ":."))), collapse = " + "))), st$d)
  st$pool <- nrow(d) - qr(Xm)$rank < 1   # no error left when only the confounded effects are left out
  st$pool_codes <- if (isTRUE(st$pool)) ps_fact_pool_suggest(st) else st$conf_codes
  st
}
