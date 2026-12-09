# Agreement between raters (or any crossed facet with >= 2 levels used as "rater") + bootstrap CI for Coef_G

.gt_pick_rater <- function(fac, md) {
  cand <- which(fac$letter %in% md$I & fac$n >= 2 & lengths(fac$nest) == 0)
  if (!length(cand)) return(NULL)
  # only facets that are clearly raters/judges/methods (a "Tasks" or "Items" facet is not a rater)
  pref <- cand[grepl("rater|judge|coder|method|scorer|grader|marker|reader|examiner|human|\\bAI\\b|ผู้ตรวจ|กรรมการ", fac$name[cand], ignore.case = TRUE)]
  if (length(pref)) pref[1] else NULL
}

.gt_icc <- function(M) {            # M: n objects x k raters (Shrout & Fleiss, 1979)
  n <- nrow(M); k <- ncol(M); g <- mean(M)
  SSR <- k * sum((rowMeans(M) - g)^2); SSC <- n * sum((colMeans(M) - g)^2)
  SSE <- sum((M - g)^2) - SSR - SSC
  MSR <- SSR / (n - 1); MSC <- SSC / (k - 1); MSE <- SSE / ((n - 1) * (k - 1))
  c(`ICC(2,1) absolute agreement, single rater`    = (MSR - MSE) / (MSR + (k - 1) * MSE + k * (MSC - MSE) / n),
    `ICC(2,k) absolute agreement, mean of raters`  = (MSR - MSE) / (MSR + (MSC - MSE) / n),
    `ICC(3,1) consistency, single rater`           = (MSR - MSE) / (MSR + (k - 1) * MSE),
    `ICC(3,k) consistency, mean of raters`         = (MSR - MSE) / MSR)
}

.gt_wkappa <- function(a, b, cats) {
  K <- length(cats); ia <- match(a, cats); ib <- match(b, cats)
  O <- table(factor(ia, 1:K), factor(ib, 1:K)); E <- outer(rowSums(O), colSums(O)) / sum(O)
  W <- outer(1:K, 1:K, function(i, j) (i - j)^2 / max(1, (K - 1))^2)
  1 - sum(W * O) / sum(W * E)
}

# rater: letter of the facet whose levels are compared (e.g. "R"). Left NULL, a crossed facet of
# generalization whose name looks like a rater (rater, judge, scorer, ...) is used if there is one.
gt_agreement <- function(arr, fac, md, rater = NULL) {
  if (anyNA(arr)) return(NULL)   # agreement statistics need complete data
  r <- if (is.null(rater)) .gt_pick_rater(fac, md) else {
    r <- match(rater, fac$letter)
    if (is.na(r) || length(fac$nest[[r]]) || fac$n[r] < 2) stop("rater must be the letter of a crossed facet with at least 2 levels.")
    r }
  if (is.null(r)) return(NULL)
  dD <- match(md$D, fac$letter); k <- fac$n[r]
  agg <- apply(arr, c(dD, r), mean)
  M <- matrix(agg, nrow = prod(fac$n[dD]), ncol = k)
  lev <- paste0(fac$name[r], " ", seq_len(k))
  dimnames(M) <- list(NULL, lev)
  pc <- stats::cor(M); pairs <- which(upper.tri(pc), arr.ind = TRUE)
  flat <- matrix(aperm(arr, c(setdiff(seq_along(fac$n), r), r)), ncol = k)
  tol <- function(t) mean(vapply(seq_len(nrow(pairs)), function(i) mean(abs(flat[, pairs[i, 1]] - flat[, pairs[i, 2]]) <= t + 1e-9), 0))
  cats <- sort(unique(as.vector(arr)))
  is_cat <- all(abs(cats - round(cats)) < 1e-9) && length(cats) <= 10 && length(cats) >= 2
  kap <- if (is_cat) mean(vapply(seq_len(nrow(pairs)), function(i) .gt_wkappa(flat[, pairs[i, 1]], flat[, pairs[i, 2]], cats), 0))
  o <- which(fac$letter %in% md$I & seq_along(fac$n) != r & fac$n >= 2 & lengths(fac$nest) == 0)[1]
  by_o <- NULL
  if (!is.na(o)) {
    a2 <- apply(arr, c(dD, o, r), mean); no <- fac$n[o]; np <- prod(fac$n[dD])
    dim(a2) <- c(np, no, k)
    by_o <- data.frame(Level = seq_len(no), Mean_r = vapply(seq_len(no), function(j) {
      cc <- stats::cor(a2[, j, ]); mean(cc[upper.tri(cc)])
    }, 0), Mean_diff = vapply(seq_len(no), function(j) { m <- colMeans(a2[, j, ]); max(m) - min(m) }, 0))
    names(by_o)[1] <- fac$name[o]
  }
  list(rater = fac$name[r], k = k, objects = paste(fac$name[dD], collapse = " x "), n_obj = nrow(M),
       means = setNames(colMeans(flat), lev), cor = pc, mean_r = mean(pc[upper.tri(pc)]),
       icc = .gt_icc(M), exact = tol(0), within1 = tol(1), kappa = kap, by_other = by_o, other = if (!is.na(o)) fac$name[o])
}

gt_report_agreement <- function(ag) {
  if (is.null(ag)) return("")
  f3 <- function(x) formatC(x, format = "f", digits = 3)
  out <- c("", "Agreement between levels of a facet", "====================================",
           sprintf("Rater facet: %s (%d levels). Objects compared: %s (n = %d). Scores averaged over other facets for correlations and ICC.", ag$rater, ag$k, ag$objects, ag$n_obj),
           "", "Mean score per level:", paste(sprintf("  %s: %s", names(ag$means), f3(ag$means)), collapse = "\n"),
           "", "Pearson correlation between levels (object means):")
  out <- c(out, utils::capture.output(print(round(ag$cor, 3))))
  out <- c(out, sprintf("Mean pairwise correlation = %s", f3(ag$mean_r)), "", "Intraclass correlation:",
           sprintf("  %s = %s", names(ag$icc), f3(ag$icc)), "",
           sprintf("Score-by-score gt_agreement (all pairs of levels): exact = %.1f%%, within 1 point = %.1f%%", 100 * ag$exact, 100 * ag$within1))
  if (!is.null(ag$kappa)) out <- c(out, sprintf("Quadratic weighted kappa (mean over pairs) = %s", f3(ag$kappa)))
  if (!is.null(ag$by_other)) { out <- c(out, "", sprintf("By %s: mean pairwise correlation across %s and largest difference between level means", ag$other, ag$objects))
    out <- c(out, utils::capture.output(print(round(ag$by_other, 3), row.names = FALSE))) }
  paste(out, collapse = "\n")
}

# Bootstrap 95% interval of Coef_G, resampling the objects of differentiation
gt_ci <- function(an_fun, arr, fac, md, B = 500, seed = 1, facets = NULL) {
  # facets = NULL : resample the objects of measurement (md$D) only  (the default, 0.1.x behaviour)
  # facets = c("P","I") : resample the levels of several crossed facets independently (0.2.0)
  fl <- if (is.null(facets)) md$D else facets
  if (!length(fl) || (is.null(facets) && length(md$D) != 1)) return(NULL)
  d <- match(fl, fac$letter); if (anyNA(d)) return(NULL)
  if (any(lengths(fac$nest[d]) > 0)) return(NULL)          # nested facets follow their parent
  # The default selection (gt_default_ci_facets) uses facets with at least 5 levels. A facet named explicitly
  # may have as few as 2: with 2-4 raters, resampling raters too gave near-nominal coverage of Phi
  # (validation/simulation_raters.R), at the cost of a conservative interval for E rho^2.
  if (any(fac$n[d] < (if (is.null(facets)) 10 else 2))) return(NULL)
  set.seed(seed)
  est <- function(a) tryCatch(an_fun(a), error = function(e) c(NA_real_, NA_real_))
  one <- function() {
    a <- arr
    for (k in d) {
      l <- rep(list(TRUE), length(dim(a))); l[[k]] <- sample(dim(a)[k], replace = TRUE)
      a <- do.call(`[`, c(list(a), l, list(drop = FALSE)))
    }
    est(a)
  }
  bt <- t(replicate(B, one()))
  bt <- bt[stats::complete.cases(bt), , drop = FALSE]; if (nrow(bt) < 50) return(NULL)
  q <- apply(bt, 2, stats::quantile, c(.025, .975)); colnames(q) <- c("relative", "absolute")
  list(q = q, B = nrow(bt), facets = fl, draws = bt)
}

# Deprecated names (before 0.4.0)
agreement <- function(...) .gt_deprecated("agreement", "gt_agreement", ...)
agreement_text <- function(...) .gt_deprecated("agreement_text", "gt_report_agreement", ...)
