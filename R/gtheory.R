# =============================================================================
# gtheory.R  --  Generalizability-theory engine in the style of EduG 6.1
#
# Re-implementation written from the published method (EduG User Guide 2010,
# Cardinet & Tourneur 1985, Cardinet/Johnson/Pini 2009, Brennan 2001).
# No code from the original Windows program is used.
#
# Scope (same as EduG): complete, balanced designs; up to 8 facets; crossed and
# nested facets; fixed / finite / infinite universes.
# =============================================================================

# ---- 1. Design objects ------------------------------------------------------

#' Parse an observation + estimation design.
#' name: facet names; id: labels such as "P", "R:T", "S:C", "X:YZ";
#' n: observed levels (levels *within* each level of the nesting facet);
#' N: universe sizes (Inf for infinite, N == n for fixed).
gt_facets <- function(name, id, n, N) {
  m <- length(id)
  if (m < 1 || m > 8) stop("An observation design needs 1 to 8 facets.")
  if (length(name) != m || length(n) != m || length(N) != m)
    stop("Facet name, id, n and N must have the same length.")
  letter <- character(m); nest <- vector("list", m)
  for (i in seq_len(m)) {
    parts <- strsplit(trimws(id[i]), ":", fixed = TRUE)[[1]]
    if (length(parts) < 1 || nchar(parts[1]) != 1)
      stop(sprintf("Facet label '%s' must start with a single letter.", id[i]))
    letter[i] <- parts[1]
    nest[[i]] <- if (length(parts) > 1)
      unlist(strsplit(paste(parts[-1], collapse = ""), "")) else character(0)
  }
  if (anyDuplicated(letter)) stop("Facet labels must be unique.")
  for (i in seq_len(m)) if (length(nest[[i]]) &&
      !all(nest[[i]] %in% letter[seq_len(i - 1)]))
    stop(sprintf("Facet %s is nested in a facet that is not declared before it.",
                 letter[i]))
  n <- as.integer(n); N <- as.numeric(N)
  if (any(is.na(n)) || any(n < 1)) stop("Observed numbers of levels must be >= 1.")
  if (any(is.na(N)) || any(N < n)) stop("A universe cannot be smaller than the observed sample.")
  structure(list(name = name, letter = letter, nest = nest, n = n, N = N, m = m),
            class = "gt_facets")
}

# Enumerate every source of variance (effect) of the design.
.gt_sources <- function(fac) {
  m <- fac$m; L <- fac$letter; out <- list()
  for (mask in seq_len(2^m - 1)) {
    inK <- bitwAnd(mask, 2^(0:(m - 1))) > 0
    K <- L[inK]
    ok <- all(vapply(which(inK), function(i) all(fac$nest[[i]] %in% K), TRUE))
    if (!ok) next
    B <- intersect(L, unique(unlist(fac$nest[inK])))
    A <- setdiff(K, B)
    nm <- paste0(paste(A, collapse = ""), if (length(B)) paste0(":", paste(B, collapse = "")) else "")
    ia <- match(A, L); ib <- match(B, L)
    df <- prod(fac$n[ia] - 1) * (if (length(ib)) prod(fac$n[ib]) else 1)
    out[[length(out) + 1]] <- list(name = nm, K = K, A = A, B = B, df = df,
                                   size = length(K), mask = mask)
  }
  ord <- order(vapply(out, `[[`, 1, "size"), vapply(out, `[[`, 1, "mask"))
  out[ord]
}

.gt_norm_name <- function(x) {  # "RC", "CR", "PR:T" -> canonical form
  vapply(strsplit(gsub("\\s", "", x), ":", fixed = TRUE), function(p) {
    a <- paste(sort(strsplit(p[1], "")[[1]]), collapse = "")
    b <- if (length(p) > 1) paste(sort(strsplit(paste(p[-1], collapse = ""), "")[[1]]), collapse = "") else ""
    if (nzchar(b)) paste0(a, ":", b) else a
  }, "")
}

# ---- 2. ANOVA ---------------------------------------------------------------

.gt_ss_raw <- function(fac, srcs, arr) {
  n <- fac$n; Ntot <- prod(n)
  Tf <- function(idx) {
    if (!length(idx)) return(sum(arr)^2 / Ntot)
    idx <- sort(idx)
    s <- apply(arr, idx, sum)
    sum(s^2) / (Ntot / prod(n[idx]))
  }
  vapply(srcs, function(s) {
    ia <- match(s$A, fac$letter); ib <- match(s$B, fac$letter)
    tot <- 0
    for (bits in 0:(2^length(ia) - 1)) {
      sel <- ia[bitwAnd(bits, 2^(seq_along(ia) - 1)) > 0]
      tot <- tot + (-1)^(length(ia) - length(sel)) * Tf(c(sel, ib))
    }
    tot
  }, 0)
}

# Expected-mean-square coefficient matrix. Row = source alpha, column = beta.
# finite = FALSE : purely random model (all universes infinite).
# finite = TRUE  : Cornfield-Tukey weights (1 - n/N) for facets in beta not in
#                  alpha; the highest-order term (the residual) always enters
#                  with weight 1.
.gt_ems <- function(fac, srcs, finite) {
  m <- fac$m; ns <- length(srcs); Ntot <- prod(fac$n)
  C <- matrix(0, ns, ns)
  for (a in seq_len(ns)) for (b in seq_len(ns)) {
    Ka <- srcs[[a]]$K; Kb <- srcs[[b]]$K
    if (!all(Ka %in% Kb)) next
    cf <- Ntot / prod(fac$n[match(Kb, fac$letter)])
    if (finite && length(Kb) < m) {
      ex <- match(setdiff(Kb, Ka), fac$letter)
      if (length(ex)) cf <- cf * prod(1 - fac$n[ex] / fac$N[ex])
    }
    C[a, b] <- cf
  }
  C
}

.gt_solve <- function(C, v, active) {
  x <- numeric(nrow(C)); idx <- which(active)
  if (length(idx)) x[idx] <- solve(C[idx, idx, drop = FALSE], v[idx])
  x
}

.gt_whimbey <- function(fac, A) {
  N <- fac$N[match(A, fac$letter)]
  prod(ifelse(is.infinite(N), 1, (N - 1) / N))
}
# finite-population factor (N - n)/(N - 1)
.gt_fpc <- function(fac, f) {
  i <- match(f, fac$letter); N <- fac$N[i]; n <- fac$n[i]
  if (!length(i)) return(1)
  prod(ifelse(is.infinite(N), 1, ifelse(N <= 1, 0, (N - n) / (N - 1))))
}

#' ANOVA + components of variance (random, mixed, corrected) + standard errors.
#' Supply raw scores as an array `arr` (dims = n, in declared facet order) or
#' sums of squares `ss` with degrees of freedom `df` (named by source).
gt_analyze <- function(fac, arr = NULL, ss = NULL, df = NULL, missing = c("reml", "henderson")) {
  missing <- match.arg(missing)
  srcs <- .gt_sources(fac); ns <- length(srcs)
  names(srcs) <- vapply(srcs, `[[`, "", "name")
  if (!is.null(arr)) {
    if (!identical(as.integer(dim(arr)), as.integer(fac$n)))
      stop("The data array does not match the declared numbers of levels.")
    if (anyNA(arr)) {
      if (missing == "reml") {
        r <- tryCatch(gt_reml(fac, arr), error = function(e) e)
        if (!inherits(r, "error")) return(r)
        h <- gt_henderson(fac, arr); h$note <- paste("REML could not be used (", conditionMessage(r), "); Henderson's Method 1 was used instead.", sep = "")
        return(h)
      }
      return(gt_henderson(fac, arr))
    }
    SS <- .gt_ss_raw(fac, srcs, arr)
    DF <- vapply(srcs, `[[`, 0, "df")
    gm <- mean(arr)
  } else {
    key <- .gt_norm_name(names(ss)); SS <- DF <- numeric(ns)
    for (i in seq_len(ns)) {
      j <- match(.gt_norm_name(srcs[[i]]$name), key)
      if (is.na(j)) stop(sprintf("Sums of squares are missing for source %s.", srcs[[i]]$name))
      SS[i] <- ss[j]; DF[i] <- df[j]
    }
    gm <- NA_real_
  }
  active <- DF > 0
  MS <- ifelse(active, SS / DF, NA_real_)
  MS0 <- ifelse(active, MS, 0)
  Cr <- .gt_ems(fac, srcs, FALSE); Cm <- .gt_ems(fac, srcs, TRUE)
  rand  <- .gt_solve(Cr, MS0, active)
  mixed <- .gt_solve(Cm, MS0, active)
  wh <- vapply(srcs, function(s) .gt_whimbey(fac, s$A), 0)
  corr <- mixed * wh
  # standard errors of the random-model components (Brennan 2001, eq. 3.?)
  se <- rep(NA_real_, ns)
  idx <- which(active)
  if (length(idx)) {
    Ainv <- solve(Cr[idx, idx, drop = FALSE])
    v <- 2 * MS0[idx]^2 / (DF[idx] + 2)
    se[idx] <- sqrt(as.vector(Ainv^2 %*% v))
  }
  structure(list(fac = fac, srcs = srcs, SS = SS, df = DF, MS = MS, rand = rand,
                 mixed = mixed, corr = corr, se = se, active = active,
                 grand_mean = gm, arr = arr), class = "gt_anova")
}


# ---- 2b. Unbalanced data: Henderson (1953) Method 1 --------------------------
# Used automatically by gt_analyze() when the data array contains NA (missing
# cells). Random universes only. Each "term" T_c = sum_l S_l^2 / n_l over the
# levels l of effect set c; E[T_c] is linear in the variance components and in
# mu^2.  Subtracting the grand-mean term removes mu^2, leaving a square linear
# system that is solved for the components.  When the data are balanced the
# solution equals the usual ANOVA (expected-mean-square) estimate.

.gt_cell_key <- function(obs, n, S) {            # mixed-radix key of the facets in S
  if (!length(S)) return(rep(1, nrow(obs)))
  k <- rep(0, nrow(obs))
  for (f in S) k <- k * n[f] + (obs[, f] - 1)
  k + 1
}
.gt_cnt <- function(k) { m <- match(k, unique(k)); tabulate(m)[m] }

.gt_effective_n <- function(fac, obs) {
  vapply(seq_len(fac$m), function(f) {
    kk <- .gt_cell_key(obs, fac$n, setdiff(seq_len(fac$m), f))
    cn <- tabulate(match(kk, unique(kk)))
    1 / mean(1 / cn)
  }, 0)
}

gt_henderson <- function(fac, arr) {
  if (any(is.finite(fac$N)))
    stop("Missing scores can be handled only when every facet is random (universe size INF). With fixed or finite facets, please complete the data or remove the incomplete units.")
  srcs <- .gt_sources(fac); ns <- length(srcs); names(srcs) <- vapply(srcs, `[[`, "", "name")
  m <- fac$m; ok <- which(!is.na(arr))
  obs <- if (m == 1) matrix(ok, ncol = 1) else which(!is.na(arr), arr.ind = TRUE)
  y <- as.vector(arr[ok]); N <- length(y)
  if (N < ns + 1) stop("Too few observed scores to estimate all variance components.")
  Kset <- lapply(srcs, function(s) match(s$K, fac$letter))
  Tc <- function(S) { k <- .gt_cell_key(obs, fac$n, S); g <- match(k, unique(k))
    sum(as.vector(rowsum(y, g))^2 / tabulate(g)) }
  coef <- function(S, Tt) { nl <- .gt_cnt(.gt_cell_key(obs, fac$n, S))
    nlu <- .gt_cnt(.gt_cell_key(obs, fac$n, union(S, Tt))); sum(nlu / nl) }
  T0 <- Tc(integer(0)); M <- matrix(0, ns, ns); rhs <- numeric(ns)
  for (a in seq_len(ns)) {
    rhs[a] <- Tc(Kset[[a]]) - T0
    for (b in seq_len(ns)) M[a, b] <- coef(Kset[[a]], Kset[[b]]) - coef(integer(0), Kset[[b]])
  }
  v <- tryCatch(solve(M, rhs), error = function(e)
    stop("The pattern of missing scores leaves some variance components inestimable (the system is singular). Check that every facet level has data in several combinations."))
  names(v) <- names(srcs)
  # Coefficients use the planned (declared) numbers of levels; the harmonic-mean numbers of observed
  # levels are kept in n_eff for the reliability of the incomplete scores (gt_gstudy(n_basis = "observed")).
  structure(list(fac = fac, fac_declared = fac, n_eff = .gt_effective_n(fac, obs), srcs = srcs, SS = rep(NA_real_, ns),
                 df = rep(NA_real_, ns), MS = rep(NA_real_, ns), rand = v, mixed = v,
                 corr = v, se = rep(NA_real_, ns), active = rep(TRUE, ns),
                 grand_mean = mean(y), arr = arr, unbalanced = TRUE,
                 n_obs = N, n_cells = prod(fac$n), method = "Henderson 1"), class = "gt_anova")
}

# ---- 2c. Unbalanced data: restricted maximum likelihood (REML) ---------------
# Average-information REML (Gilmour, Thompson & Cullis 1995) for random designs
# with missing cells, in base R.  Every source t has covariance theta_t * Z_t Z_t';
# the highest-order source (one score per cell) is the residual.  Estimates are
# kept >= 0 (boundary).  Starting values come from Henderson's Method 1.
gt_reml <- function(fac, arr, maxit = 200, tol = 1e-8, max_q = 2000) {
  h <- gt_henderson(fac, arr)                       # checks random facets; starting values
  srcs <- h$srcs; ns <- length(srcs); m <- fac$m; nr <- ns - 1   # last source = residual (one score per cell)
  ok <- which(!is.na(arr)); obs <- if (m == 1) matrix(ok, ncol = 1) else which(!is.na(arr), arr.ind = TRUE)
  y <- as.vector(arr[ok]); N <- length(y)
  g <- lapply(srcs[seq_len(nr)], function(s) { k <- .gt_cell_key(obs, fac$n, match(s$K, fac$letter)); match(k, unique(k)) })
  qt <- vapply(g, max, 0); off <- c(0, cumsum(qt))[seq_len(nr)]; q <- sum(qt); blk <- rep(seq_len(nr), qt)
  if (q > max_q) stop(sprintf("REML needs %d random effects, more than the limit of %d in this version.", q, max_q))
  # Z'Z from the incidence of observations (no N x q matrix is formed)
  col <- vapply(seq_len(nr), function(t) off[t] + g[[t]], numeric(N)); if (N == 1) col <- matrix(col, 1)
  ZZ <- matrix(0, q, q)
  for (s in seq_len(nr)) for (t in seq_len(nr)) { li <- col[, s] + (col[, t] - 1) * q; tb <- tabulate(li, q * q); ZZ <- ZZ + tb }
  Zt <- function(v) unlist(lapply(seq_len(nr), function(t) as.vector(rowsum(v, g[[t]], reorder = TRUE))), use.names = FALSE)
  Zw <- function(w, A) { out <- numeric(N); for (t in unique(blk[A])) { ww <- numeric(qt[t]); ii <- A[blk[A] == t]; ww[ii - off[t]] <- w[match(ii, A)]; out <- out + ww[g[[t]]] }; out }
  vy <- stats::var(y)
  fit <- function(th) {
    se <- th[ns]; A <- which(rep(th[seq_len(nr)], qt) > 0); qA <- length(A); R <- NULL
    if (qA) { C <- ZZ[A, A, drop = FALSE]; diag(C) <- diag(C) + se / rep(th[seq_len(nr)], qt)[A]
      R <- tryCatch(chol(C), error = function(e) NULL); if (is.null(R)) return(list(l = -Inf)) }
    Vi <- function(v) { if (!qA) return(v / se); u <- Zt(v)[A]; w <- backsolve(R, backsolve(R, u, transpose = TRUE)); (v - Zw(w, A)) / se }
    v1 <- Vi(rep(1, N)); s1 <- sum(v1); viy <- Vi(y); Py <- viy - v1 * sum(viy) / s1
    ld <- (N - qA) * log(se) + (if (qA) sum(log(rep(th[seq_len(nr)], qt)[A])) + 2 * sum(log(diag(R))) else 0)
    list(l = -.5 * ld - .5 * log(s1) - .5 * sum(y * Py), A = A, R = R, Vi = Vi, v1 = v1, s1 = s1, Py = Py, se = se) }
  th <- pmax(h$rand, 0); if (!any(th[seq_len(nr)] > 0)) th[seq_len(nr)] <- .1 * vy
  th[seq_len(nr)] <- pmax(th[seq_len(nr)], 1e-3 * vy); th[ns] <- max(th[ns], 1e-2 * vy)
  cur <- fit(th); conv <- FALSE; it <- 0
  for (it in seq_len(maxit)) {
    A <- cur$A; se <- cur$se; P <- function(v) { x <- cur$Vi(v); x - cur$v1 * sum(cur$v1 * v) / cur$s1 }
    u1 <- Zt(cur$v1); uPy <- Zt(cur$Py)
    # traces from diag(C^-1) only: Z_A'Z_A = C - D with D = diag(se / theta)
    dfull <- se / rep(th[seq_len(nr)], qt); cd <- numeric(q)
    if (length(A)) cd[A] <- diag(chol2inv(cur$R))
    trZViZ <- vapply(seq_len(nr), function(t) {
      ii <- which(blk == t)
      if (th[t] > 0) return((sum(dfull[ii]) - sum(dfull[ii]^2 * cd[ii])) / se)
      if (!length(A)) return(N / se)
      B <- backsolve(cur$R, ZZ[A, ii, drop = FALSE], transpose = TRUE); (N - sum(B^2)) / se }, 0)
    trVi <- if (length(A)) (N - length(A) + sum(dfull[A] * cd[A])) / se else N / se
    grad <- c(vapply(seq_len(nr), function(t) -.5 * (trZViZ[t] - sum(u1[blk == t]^2) / cur$s1) + .5 * sum(uPy[blk == t]^2), 0),
              -.5 * (trVi - sum(cur$v1^2) / cur$s1) + .5 * sum(cur$Py^2))
    KPy <- c(lapply(seq_len(nr), function(t) uPy[blk == t][g[[t]]]), list(cur$Py))
    PK <- lapply(KPy, P)
    AI <- matrix(0, ns, ns); for (a in seq_len(ns)) for (b in a:ns) AI[a, b] <- AI[b, a] <- .5 * sum(KPy[[a]] * PK[[b]])
    free <- th > 0 | grad > 0; free[ns] <- TRUE
    step <- numeric(ns); step[free] <- tryCatch(solve(AI[free, free, drop = FALSE], grad[free]), error = function(e) grad[free] / pmax(diag(AI)[free], 1e-12))
    lam <- 1
    repeat {
      new <- th + lam * step; new[seq_len(nr)][new[seq_len(nr)] < 1e-6 * vy] <- 0; new[ns] <- max(new[ns], 1e-8 * vy)
      nx <- fit(new); if (is.finite(nx$l) && nx$l >= cur$l - 1e-10) break
      lam <- lam / 2; if (lam < 1e-6) { new <- th; nx <- cur; break } }
    done <- max(abs(new - th) / (abs(th) + 1e-3 * vy)) < 1e-6 || abs(nx$l - cur$l) < tol
    th <- new; cur <- nx; if (done) { conv <- TRUE; break }
  }
  # Polish with a bounded quasi-Newton search: guards against the rare stall of the
  # average-information steps on the boundary (very sparse data, residual near zero).
  if (q <= 300 || th[ns] < 1e-4 * vy) {
    lo <- c(rep(0, nr), 1e-8 * vy); f0 <- function(x) { r <- fit(pmax(x, lo)); if (is.finite(r$l)) -r$l else 1e100 }
    o <- tryCatch(stats::optim(th, f0, method = "L-BFGS-B", lower = lo, control = list(maxit = 200, factr = 1e5)), error = function(e) NULL)
    if (!is.null(o) && -o$value > cur$l + 1e-7) { th <- pmax(o$par, lo); th[seq_len(nr)][th[seq_len(nr)] < 1e-6 * vy] <- 0; nx <- fit(th); if (nx$l >= cur$l) cur <- nx else th <- th }
  }
  if (!conv) warning("REML did not converge; results may be inaccurate.")
  se <- rep(NA_real_, ns); inn <- c(th[seq_len(nr)] > 0, TRUE)
  inv <- tryCatch(solve(AI[inn, inn, drop = FALSE]), error = function(e) NULL)
  if (!is.null(inv)) se[inn] <- sqrt(pmax(diag(inv), 0))
  names(th) <- names(srcs)
  out <- h; out$rand <- out$mixed <- out$corr <- th; out$se <- se; out$method <- "REML"
  out$reml <- list(loglik = cur$l, iterations = it, converged = conv, n_effects = q)
  if (th[ns] < 1e-4 * vy) out$note <- "The residual variance was estimated at almost zero: the data are too sparse to separate the residual from the other components, so the results are unreliable."
  out
}

# ---- 3. Measurement design, G study, Phi(lambda) ----------------------------

gt_parse_measurement <- function(txt, fac) {
  txt <- gsub("\\s", "", txt)
  parts <- strsplit(txt, "/", fixed = TRUE)[[1]]
  if (length(parts) > 2 || length(parts) < 1) stop("Write the measurement design as e.g. P/RT.")
  D <- if (nzchar(parts[1])) strsplit(parts[1], "")[[1]] else character(0)
  I <- if (length(parts) == 2 && nzchar(parts[2])) strsplit(parts[2], "")[[1]] else character(0)
  if (anyDuplicated(c(D, I))) stop("A facet cannot appear twice in the measurement design.")
  unk <- setdiff(c(D, I), fac$letter)
  if (length(unk)) stop(sprintf("Unknown facet label(s) in the measurement design: %s", paste(unk, collapse = ",")))
  miss <- setdiff(fac$letter, c(D, I))
  if (length(miss)) stop(sprintf("All observed facets must appear in the measurement design. Missing: %s", paste(miss, collapse = ",")))
  for (d in D) {
    bad <- intersect(fac$nest[[match(d, fac$letter)]], I)
    if (length(bad)) stop(sprintf(
      "Facet %s (differentiation) is nested in instrumentation facet %s: true and error variance are confounded, so reliability cannot be estimated.",
      d, paste(bad, collapse = ",")))
  }
  list(D = D, I = I)
}

gt_gstudy <- function(an, md, n_basis = c("planned", "observed")) {
  n_basis <- match.arg(n_basis)
  fac <- an$fac; D <- md$D; I <- md$I; srcs <- an$srcs; ns <- length(srcs)
  # With missing scores, "planned" uses the declared numbers of levels (the measurement procedure as
  # designed); "observed" uses the harmonic mean of the observed numbers of levels (Brennan 2001, ch. 7),
  # i.e. the reliability of the incomplete scores actually collected.
  if (n_basis == "observed" && !is.null(an$n_eff)) fac$n <- an$n_eff
  used <- pmax(0, an$corr); used[!an$active] <- 0
  tru <- rel <- abs <- W <- numeric(ns)
  for (i in seq_len(ns)) {
    s <- srcs[[i]]
    inD <- all(s$K %in% D); hasD <- any(s$K %in% D); hasI <- any(s$K %in% I)
    nI <- fac$n[match(intersect(s$K, I), fac$letter)]
    # The highest-order source is confounded with residual error (Brennan, 2001):
    # random noise does not sum to zero over a fixed facet, so fixed facets
    # (n = N) are left out of its finite-population correction.
    fpcA <- intersect(s$A, I)
    if (all(fac$letter %in% s$A)) {
      fpcA <- setdiff(fpcA, fac$letter[is.finite(fac$N) & fac$n >= fac$N])
      if (an$active[i]) used[i] <- max(0, an$mixed[i])  # residual: no Whimbey shrinkage
    }
    adj <- (if (length(nI)) 1 / prod(nI) else 1) * .gt_fpc(fac, fpcA)
    if (inD) tru[i] <- used[i]
    if (hasD && hasI) rel[i] <- used[i] * adj
    if (hasI) abs[i] <- used[i] * adj
    W[i] <- used[i] / prod(fac$n[match(s$K, fac$letter)]) * .gt_fpc(fac, s$A)
  }
  vt <- sum(tru); vr <- sum(rel); va <- sum(abs)
  tab <- data.frame(Source = names(srcs), Corrected = an$corr, True = tru,
                    Relative = rel, Absolute = abs,
                    PctRel = if (vr > 0) 100 * rel / vr else 0,
                    PctAbs = if (va > 0) 100 * abs / va else 0,
                    stringsAsFactors = FALSE, row.names = NULL)
  list(table = tab, var_true = vt, var_rel = vr, var_abs = va,
       sd_rel = sqrt(vr), sd_abs = sqrt(va),
       coef_rel = if (length(D)) vt / (vt + vr) else NA_real_,
       coef_abs = if (length(D)) vt / (vt + va) else NA_real_,
       W = sum(W), grand_mean = an$grand_mean, md = md)
}

gt_phi_lambda <- function(gs, lambda) {
  if (is.na(gs$grand_mean)) stop("Phi(lambda) needs raw scores (it uses the grand mean).")
  B2 <- (gs$grand_mean - lambda)^2
  raw <- (gs$var_true + B2 - gs$W) / (gs$var_true + gs$var_abs + B2 - gs$W)
  list(lambda = lambda, raw = raw, phi = gs$coef_abs,
       restricted = raw < gs$coef_abs, value = max(raw, gs$coef_abs))
}

# ---- 4. D study / optimization ---------------------------------------------

#' Recompute everything for an alternative design (n', N') starting from the
#' random-model components of the G study ("what if the data had been
#' collected with n' levels?"). n/N entries are named by facet letter;
#' omitted facets keep their G-study values.
gt_dstudy <- function(an, md, n = NULL, N = NULL) {
  fac <- an$fac
  f2 <- fac
  if (!is.null(n)) f2$n[match(names(n), fac$letter)] <- as.integer(n)
  if (!is.null(N)) f2$N[match(names(N), fac$letter)] <- as.numeric(N)
  f2$N <- pmax(f2$N, f2$n)
  fixed_before <- fac$N == fac$n
  f2$N[fixed_before & is.null(N)] <- f2$n[fixed_before & is.null(N)]
  srcs <- .gt_sources(f2); names(srcs) <- vapply(srcs, `[[`, "", "name")
  DF <- vapply(srcs, `[[`, 0, "df")
  # A source keeps the status it had in the G study: with one level of a facet in the D study (n = 1) its
  # degrees of freedom are 0, but its variance still enters the error (it is confounded, not absent).
  active <- an$active[match(names(srcs), names(an$srcs))]; active[is.na(active)] <- DF[is.na(active)] > 0
  EMS <- as.vector(.gt_ems(f2, srcs, FALSE) %*% an$rand)
  mixed <- .gt_solve(.gt_ems(f2, srcs, TRUE), EMS, active)
  wh <- vapply(srcs, function(s) .gt_whimbey(f2, s$A), 0)
  an2 <- an; an2$fac <- f2; an2$srcs <- srcs; an2$df <- DF; an2$active <- active
  an2$mixed <- mixed; an2$corr <- mixed * wh
  gs <- gt_gstudy(an2, md); gs$fac <- f2; gs
}

# ---- 5. G-Facets analysis ---------------------------------------------------

gt_gfacets <- function(an, md, facet) {
  fac <- an$fac; i <- match(facet, fac$letter)
  if (is.na(i)) stop("Unknown facet.")
  if (length(fac$nest[[i]])) stop("A nested facet cannot be analysed with G-Facets.")
  if (!(facet %in% md$I)) stop("G-Facets applies to instrumentation facets only.")
  if (is.null(an$arr)) stop("G-Facets needs raw scores.")
  n <- fac$n[i]
  res <- data.frame(Level = seq_len(n), Relative = NA_real_, Absolute = NA_real_)
  for (j in seq_len(n)) {
    idx <- rep(list(TRUE), fac$m); idx[[i]] <- setdiff(seq_len(n), j)
    arr2 <- do.call(`[`, c(list(an$arr), idx, list(drop = FALSE)))
    f2 <- fac; f2$n[i] <- n - 1L
    if (fac$N[i] == n) f2$N[i] <- n - 1
    an2 <- gt_analyze(f2, arr = arr2)
    gs <- gt_gstudy(an2, md)
    res$Relative[j] <- gs$coef_rel; res$Absolute[j] <- gs$coef_abs
  }
  res
}

# ---- 6. Means and variances -------------------------------------------------

gt_means <- function(fac, arr, sets) {
  # sets: list of character vectors of facet letters, e.g. list("P", c("P","T"))
  lapply(sets, function(S) {
    idx <- sort(match(S, fac$letter))
    if (!length(idx)) return(NULL)
    perm <- c(idx, setdiff(seq_len(fac$m), idx))
    a <- aperm(arr, perm)
    d <- dim(a); k <- length(idx)
    m <- matrix(a, nrow = prod(d[seq_len(k)]))
    grid <- expand.grid(lapply(d[seq_len(k)], seq_len))
    names(grid) <- fac$letter[idx]
    data.frame(grid, Mean = rowMeans(m),
               Variance = apply(m, 1, function(v) mean((v - mean(v))^2)),
               check.names = FALSE)
  })
}

# ---- 7. Data helpers --------------------------------------------------------

gt_array_from_vector <- function(v, fac) {
  if (length(v) != prod(fac$n))
    stop(sprintf("The data file has %d values but the design expects %d.",
                 length(v), prod(fac$n)))
  # EduG order: first facet changes slowest, last facet fastest
  aperm(array(v, dim = rev(fac$n)), rev(seq_len(fac$m)))
}

gt_array_from_long <- function(df, fac, value = "score", allow_missing = FALSE) {
  need <- c(fac$letter, value)
  if (!all(need %in% names(df))) stop(sprintf("Columns required: %s", paste(need, collapse = ", ")))
  lev <- lapply(fac$letter, function(l) sort(unique(df[[l]])))
  if (any(lengths(lev) != fac$n)) stop("Number of distinct levels in the file differs from the declared design.")
  arr <- array(NA_real_, dim = fac$n)
  idx <- do.call(cbind, lapply(seq_len(fac$m), function(k) match(df[[fac$letter[k]]], lev[[k]])))
  if (anyDuplicated(idx)) stop("Duplicate rows found for some facet combinations.")
  arr[idx] <- df[[value]]
  if (anyNA(arr) && !allow_missing)
    stop("Data are incomplete: some facet combinations have no score. If scores are truly missing, tick 'Some scores are missing' (random facets only).")
  if (allow_missing && all(is.na(arr))) stop("No scores found.")
  arr
}

# ---- 8. Plain-text reports (EduG-like) -------------------------------------

.gt_fmt <- function(x, d = 4) ifelse(is.na(x), "   .   ", formatC(x, format = "f", digits = d))

gt_report_design <- function(fac, md = NULL, title = "") {
  df <- data.frame(Facet = fac$name, Label = vapply(seq_len(fac$m), function(i)
    paste0(fac$letter[i], if (length(fac$nest[[i]])) paste0(":", paste(fac$nest[[i]], collapse = "")) else ""), ""),
    Observed = fac$n, Universe = ifelse(is.infinite(fac$N), "INF", format(fac$N)),
    Status = ifelse(fac$N == fac$n, "fixed", ifelse(is.infinite(fac$N), "random", "finite")))
  out <- c(if (nzchar(title)) c(title, strrep("=", nchar(title))),
           "Observation & estimation design", capture.output(print(df, row.names = FALSE)))
  if (!is.null(md)) out <- c(out, "", sprintf("Measurement design: %s / %s",
        paste(md$D, collapse = ""), paste(md$I, collapse = "")))
  paste(out, collapse = "\n")
}

gt_report_anova <- function(an) {
  t <- data.frame(Source = names(an$srcs), SS = .gt_fmt(an$SS), df = an$df,
                  MS = .gt_fmt(an$MS), Random = .gt_fmt(ifelse(an$active, an$rand, NA)),
                  Mixed = .gt_fmt(ifelse(an$active, an$mixed, NA)),
                  Corrected = .gt_fmt(ifelse(an$active, an$corr, NA)),
                  Pct = ifelse(an$active, formatC(100 * pmax(0, an$corr) / sum(pmax(0, an$corr[an$active])), format = "f", digits = 1), "."),
                  SE = .gt_fmt(an$se))
  head <- if (isTRUE(an$unbalanced)) sprintf("Variance components estimated by %s from %d of %d scores (SS, df and MS are not defined for incomplete data)",
    if (identical(an$method, "REML")) "REML" else "Henderson's Method 1", an$n_obs, an$n_cells) else "Analysis of variance"
  paste(c(head, capture.output(print(t, row.names = FALSE, right = TRUE))), collapse = "\n")
}

gt_report_gstudy <- function(gs) {
  t <- gs$table; t <- data.frame(Source = t$Source, True = .gt_fmt(t$True),
       Relative = .gt_fmt(t$Relative), PctRel = formatC(t$PctRel, format = "f", digits = 1),
       Absolute = .gt_fmt(t$Absolute), PctAbs = formatC(t$PctAbs, format = "f", digits = 1))
  tail <- c(sprintf("Sum of variances    true = %s   relative error = %s   absolute error = %s",
                    .gt_fmt(gs$var_true), .gt_fmt(gs$var_rel), .gt_fmt(gs$var_abs)),
            sprintf("Standard deviation  relative = %s   absolute = %s", .gt_fmt(gs$sd_rel), .gt_fmt(gs$sd_abs)),
            sprintf("Coef_G relative = %s    Coef_G absolute = %s",
                    formatC(gs$coef_rel, format = "f", digits = 3), formatC(gs$coef_abs, format = "f", digits = 3)),
            if (!is.na(gs$grand_mean)) sprintf("Grand mean = %s   sampling variance of grand mean = %s   SE = %s",
                    .gt_fmt(gs$grand_mean), .gt_fmt(gs$W), .gt_fmt(sqrt(gs$W))))
  paste(c("G study", capture.output(print(t, row.names = FALSE, right = TRUE)), "", tail), collapse = "\n")
}

gt_report_phi <- function(p) {
  paste(c("Estimate of Phi(lambda)", sprintf("Cut score = lambda = %s", p$lambda),
          if (p$restricted) sprintf("Restricted estimate of Phi(lambda) = %.3f   Raw estimate of Phi(lambda) = %.3f", p$value, p$raw)
          else sprintf("Estimate of Phi(lambda) = %.3f", p$value)), collapse = "\n")
}

# ---- Naming --------------------------------------------------------------------
# Public functions are named gt_<name>; internal helpers start with a dot (.gt_<name>).
# Names used before version 0.4.0 remain available as deprecated aliases that warn once per session.
.gt_deprecated <- function(old, new, ...) {
  flag <- paste0(".gt_warned_", old)
  if (!isTRUE(getOption(flag))) {
    warning(sprintf("%s() is deprecated since GTLab 0.4.0; use %s() instead.", old, new), call. = FALSE)
    options(setNames(list(TRUE), flag))
  }
  get(new, envir = parent.frame(), mode = "function")(...)   # looked up where the alias was defined
}
