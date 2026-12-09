# Helpers shared by the Shiny app (input parsing and report assembly)

# remove UTF-8 BOM (Excel on Windows) and stray carriage returns
.gt_clean_lines <- function(x) sub("^(\ufeff|\u00ef\u00bb\u00bf)", "", gsub("\r", "", x))

.gt_parse_universe <- function(x) {
  x <- toupper(trimws(x))
  if (x %in% c("I", "INF", "INFINITE", "INFINITY")) Inf else as.numeric(x)
}

# One facet per line:  Name ; label ; observed levels ; universe size (INF, or a number)
.gt_parse_design_text <- function(txt) {
  lines <- trimws(strsplit(txt, "\n")[[1]]); lines <- lines[nzchar(lines)]
  if (!length(lines)) stop("Declare at least one facet.")
  p <- strsplit(lines, "[;\t]")
  if (any(lengths(p) != 4)) stop("Each facet line needs 4 fields: Name ; label ; observed levels ; universe size.")
  gt_facets(name = trimws(vapply(p, `[`, "", 1)), id = trimws(vapply(p, `[`, "", 2)),
            n = as.numeric(vapply(p, `[`, "", 3)), N = vapply(vapply(p, `[`, "", 4), .gt_parse_universe, 0))
}

gt_read_scores <- function(lines, fac, allow_missing = FALSE) {
  lines <- .gt_clean_lines(lines)
  lines <- lines[nzchar(trimws(lines))]
  tok <- strsplit(trimws(lines[1]), "[;,\t ]+")[[1]]
  if (anyNA(suppressWarnings(as.numeric(tok[!tok %in% c("NA", ".")])))) {
    sep <- if (grepl(";", lines[1])) ";" else if (grepl("\t", lines[1])) "\t" else ","
    df <- utils::read.table(text = lines, header = TRUE, sep = sep, stringsAsFactors = FALSE, strip.white = TRUE)
    val <- if ("score" %in% names(df)) "score" else names(df)[ncol(df)]
    gt_array_from_long(df, fac, val, allow_missing)
  } else {
    v <- suppressWarnings(as.numeric(unlist(strsplit(trimws(lines), "[;,\t ]+"))))  # "NA" and "." become NA
    if (anyNA(v) && !allow_missing) stop("The data contain non-numeric or missing values.")
    gt_array_from_vector(v, fac)
  }
}

gt_read_ss <- function(lines) {
  lines <- .gt_clean_lines(lines)
  lines <- lines[nzchar(trimws(lines))]
  p <- strsplit(trimws(lines), "[;\t,]")
  if (any(lengths(p) < 3)) stop("Each line needs: source ; sum of squares ; degrees of freedom.")
  list(src = trimws(vapply(p, `[`, "", 1)),
       ss = as.numeric(vapply(p, `[`, "", 2)), df = as.numeric(vapply(p, `[`, "", 3)))
}

# Optimization options, one per line, e.g.  "R=5, T=3"  and universe sizes  "N.P=500"
.gt_parse_options <- function(txt) {
  lines <- trimws(strsplit(txt, "\n")[[1]]); lines <- lines[nzchar(lines)]
  lapply(lines, function(l) {
    kv <- trimws(strsplit(l, ",")[[1]]); n <- N <- numeric(0)
    for (x in kv) {
      a <- trimws(strsplit(x, "=")[[1]]); if (length(a) != 2) stop(sprintf("Cannot read '%s' (use R=5 or N.P=500).", x))
      if (grepl("^N\\.", a[1])) N[sub("^N\\.", "", a[1])] <- .gt_parse_universe(a[2]) else n[a[1]] <- as.numeric(a[2])
    }
    list(n = n, N = N, label = l)
  })
}

gt_dstudy_table <- function(an, md, opts) {
  rows <- lapply(seq_along(opts), function(i) {
    o <- opts[[i]]
    g <- gt_dstudy(an, md, n = if (length(o$n)) o$n else NULL, N = if (length(o$N)) o$N else NULL)
    data.frame(Option = i, Design = o$label, setNames(as.list(g$fac$n), paste0("n.", g$fac$letter)),
               Coef_G_rel = round(g$coef_rel, 3), Coef_G_abs = round(g$coef_abs, 3),
               Var_true = round(g$var_true, 4), Var_rel = round(g$var_rel, 4), Var_abs = round(g$var_abs, 4),
               SD_rel = round(g$sd_rel, 4), SD_abs = round(g$sd_abs, 4), check.names = FALSE)
  })
  do.call(rbind, rows)
}

gt_report <- function(title, fac, md, an, show_anova, show_g, lambda, opt_text, gfacets, means_sets) {
  out <- c(gt_report_design(fac, md, title), "")
  if (show_anova) out <- c(out, gt_report_anova(an), "")
  gs <- gt_gstudy(an, md)
  if (show_g) { out <- c(out, gt_report_gstudy(gs), "")
    oc <- .gt_observed_coefs(an, md)
    if (!is.null(oc)) out <- c(out, sprintf("Coefficients above are for the declared design. For the scores collected (harmonic means: %s): Coef_G relative = %.3f    Coef_G absolute = %.3f%s",
      oc$levels, oc$gs$coef_rel, oc$gs$coef_abs, if (oc$sparse) "  <- report these: far fewer levels were observed than declared" else ""), "") }
  if (!is.null(lambda) && !is.na(lambda)) out <- c(out, gt_report_phi(gt_phi_lambda(gs, lambda)), "")
  if (nzchar(trimws(opt_text))) {
    tb <- gt_dstudy_table(an, md, .gt_parse_options(opt_text))
    out <- c(out, "Optimization (D study)", capture.output(print(tb, row.names = FALSE)), "")
  }
  for (f in gfacets) {
    gf <- gt_gfacets(an, md, f)
    out <- c(out, sprintf("G-Facets analysis: facet %s (coefficients when the level is excluded)", f),
             capture.output(print(round(gf, 3), row.names = FALSE)), "")
  }
  if (length(means_sets) && !is.null(an$arr)) {
    ms <- gt_means(fac, an$arr, means_sets)
    for (k in seq_along(ms)) out <- c(out, sprintf("Means: %s", paste(means_sets[[k]], collapse = "")),
        capture.output(print(round(ms[[k]], 4), row.names = FALSE)), "")
  }
  paste(out, collapse = "\n")
}

# Line plot of Coef_G relative / absolute across the optimization options
gt_plot_dstudy <- function(tb, title = "Coef_G by D-study option", threshold = 0.80) {
  k <- nrow(tb); x <- seq_len(k)
  rng <- range(c(tb$Coef_G_rel, tb$Coef_G_abs, threshold), na.rm = TRUE)
  yl <- c(max(0, rng[1] - 0.08), min(1, rng[2] + 0.08))
  op <- par(mar = c(6, 4.5, 3, 1)); on.exit(par(op))
  plot(x, tb$Coef_G_rel, type = "n", ylim = yl, xlim = c(0.7, k + 0.3), xaxt = "n",
       xlab = "", ylab = "Coef_G", main = title)
  axis(1, at = x, labels = tb$Design, las = 2, cex.axis = 0.85)
  mtext("D-study option (levels of the instrumentation facets)", side = 1, line = 5)
  abline(h = threshold, lty = 3, col = "grey40"); text(0.7, threshold, "0.80", pos = 3, cex = 0.8, col = "grey40")
  lines(x, tb$Coef_G_rel, type = "b", pch = 16, lwd = 2, col = "#1f77b4")
  lines(x, tb$Coef_G_abs, type = "b", pch = 17, lwd = 2, lty = 2, col = "#d62728")
  text(x, tb$Coef_G_rel, sprintf("%.3f", tb$Coef_G_rel), pos = 3, cex = 0.75, col = "#1f77b4")
  text(x, tb$Coef_G_abs, sprintf("%.3f", tb$Coef_G_abs), pos = 1, cex = 0.75, col = "#d62728")
  legend("bottomright", c("Coef_G relative", "Coef_G absolute"), col = c("#1f77b4", "#d62728"),
         lty = c(1, 2), pch = c(16, 17), lwd = 2, bty = "n")
}

`%||%` <- function(a, b) if (is.null(a) || !length(a)) b else a

# Plain-language reading of the G-study result
gt_interpret <- function(gs, md, fac) {
  if (is.na(gs$coef_rel)) return("No facet was chosen for comparison, so reliability coefficients are not defined.")
  lvl <- function(x) if (x >= 0.80) "meets the common 0.80 benchmark" else if (x >= 0.70) "is acceptable for low-stakes use but below 0.80" else "is low (below 0.70)"
  s1 <- sprintf("Relative reliability (ranking the objects you compare) %s. Absolute reliability (comparing scores with a fixed standard) %s.", lvl(gs$coef_rel), lvl(gs$coef_abs))
  tb <- gs$table; i <- which.max(tb$Absolute)
  if (length(i) && tb$Absolute[i] > 0) {
    letters_in <- setdiff(strsplit(gsub(":", "", tb$Source[i]), "")[[1]], md$D)
    can <- letters_in[letters_in %in% fac$letter]
    can <- can[fac$N[match(can, fac$letter)] > fac$n[match(can, fac$letter)]]
    nm <- fac$name[match(can, fac$letter)]
    s2 <- sprintf(" The largest source of error is %s (%.0f%% of absolute error).", tb$Source[i], tb$PctAbs[i])
    if (length(nm)) s2 <- paste0(s2, " Using more levels of ", paste(nm, collapse = " or "), " should help most.")
  } else s2 <- ""
  paste0(s1, s2)
}

# Suggested what-if options when the user has not typed any
.gt_auto_options <- function(fac) {
  cur <- function(over = NULL) { n <- setNames(fac$n, fac$letter); if (length(over)) n[names(over)] <- over; n }
  fmt <- function(n, ch) paste(sprintf("%s=%d", ch, n[ch]), collapse = ", ")
  free <- fac$letter[fac$N > fac$n]
  if (!length(free)) return("")
  lines <- fmt(cur(), free)
  for (f in free) lines <- c(lines, fmt(cur(setNames(2L * fac$n[match(f, fac$letter)], f)), free))
  if (length(free) > 1) lines <- c(lines, fmt(cur(setNames(2L * fac$n[match(free, fac$letter)], free)), free))
  paste(utils::head(unique(lines), 5), collapse = "\n")
}


# Wide tables -> long lines.  Rows = facet 1, columns = facet 2, one file per level of facet 3 (if any).
gt_read_wide <- function(path, name, allow_missing = FALSE) {
  if (grepl("\\.xlsx?$", name, ignore.case = TRUE)) {
    if (!requireNamespace("readxl", quietly = TRUE)) stop(sprintf("%s is an Excel file. Save it as CSV (File > Save As > CSV) or install the readxl package.", name))
    m <- as.data.frame(readxl::read_excel(path, col_names = FALSE))
  } else {
    lines <- .gt_clean_lines(readLines(path, warn = FALSE)); lines <- lines[nzchar(trimws(lines))]
    sep <- if (grepl(";", lines[1])) ";" else if (grepl("\t", lines[1])) "\t" else if (grepl(",", lines[1])) "," else ""
    m <- utils::read.table(text = lines, sep = sep, header = FALSE, stringsAsFactors = FALSE, strip.white = TRUE, fill = FALSE)
  }
  # drop a text header row / first text column if present
  r1 <- trimws(as.character(unlist(m[1, ]))); r1 <- r1[!is.na(r1) & !r1 %in% c("", "NA", ".")]
  if (anyNA(suppressWarnings(as.numeric(r1)))) m <- m[-1, , drop = FALSE]
  m <- as.data.frame(lapply(m, function(x) suppressWarnings(as.numeric(x))))
  if (anyNA(m) && !allow_missing) stop(sprintf("%s has empty or non-numeric cells (first problem: row %d).", name, which(rowSums(is.na(m)) > 0)[1]))
  as.matrix(m)
}

gt_wide_to_long <- function(files, fac, allow_missing = FALSE) {
  if (fac$m < 2 || fac$m > 3 || any(vapply(fac$nest, length, 0) > 0))
    stop("Wide tables work for crossed designs with 2 or 3 facets. Use the long CSV template for other designs.")
  files <- files[order(files$name), , drop = FALSE]
  k <- if (fac$m == 3) fac$n[3] else 1L
  # read every file, then stack them: k files of n1 rows, or one file of k*n1 rows (blocks stacked), both work
  ms <- lapply(seq_len(nrow(files)), function(r) gt_read_wide(files$datapath[r], files$name[r], allow_missing))
  for (r in seq_along(ms)) if (ncol(ms[[r]]) != fac$n[2])
    stop(sprintf("%s has %d columns, but the design expects %d %s (columns).", files$name[r], ncol(ms[[r]]), fac$n[2], fac$name[2]))
  m <- do.call(rbind, ms)
  if (nrow(m) != fac$n[1] * k)
    stop(sprintf("Found %d rows in total, but the design expects %d %s x %d = %d rows (%s). Either upload %d file(s) of %d rows, or one file with all %d rows stacked in order.",
      nrow(m), fac$n[1], fac$name[1], k, fac$n[1] * k, if (k > 1) sprintf("the %d blocks of %s stacked in level order", k, fac$name[3]) else "one table", k, fac$n[1], fac$n[1] * k))
  df <- do.call(rbind, lapply(seq_len(k), function(r) {
    blk <- m[(r - 1) * fac$n[1] + seq_len(fac$n[1]), , drop = FALSE]
    d <- data.frame(a = rep(seq_len(fac$n[1]), times = fac$n[2]), b = rep(seq_len(fac$n[2]), each = fac$n[1]), c = r, score = as.vector(blk))
    names(d)[1:2] <- fac$letter[1:2]; if (fac$m == 3) names(d)[3] <- fac$letter[3] else d$c <- NULL
    d }))
  c(paste(names(df), collapse = ","), do.call(paste, c(df, sep = ",")))
}

# ---- 0.2.0: warnings, automatic bootstrap facets, reproducible script ---------

# Facets to resample when the user leaves the box empty: every facet if all are crossed and random
# (the case checked by simulation), otherwise the differentiation facet only.
gt_default_ci_facets <- function(fac, md) {
  # crossed random facets with at least 5 levels; used when the differentiated facet is among them and at least one other qualifies
  ok <- lengths(fac$nest) == 0 & is.infinite(fac$N) & fac$n >= 5 & !vapply(fac$letter, function(l) any(vapply(fac$nest, function(x) l %in% x, TRUE)), TRUE)
  f <- fac$letter[ok]
  if (length(md$D) == 1 && md$D %in% f && length(f) >= 2) f else NULL
}

# Coefficients for the scores actually collected (harmonic-mean numbers of observed levels) when data are
# incomplete. sparse = TRUE when some facet of generalization was observed, per object of measurement, at fewer
# than 75% of its declared levels (for example 2 of 8 raters per person): the declared-design coefficients then
# describe a mean over levels that no one received.
.gt_observed_coefs <- function(an, md, threshold = 0.75) {
  if (!isTRUE(an$unbalanced) || is.null(an$n_eff) || !length(md$D) || !length(md$I)) return(NULL)
  fd <- an$fac_declared; ii <- match(md$I, fd$letter)
  ratio <- an$n_eff[ii] / fd$n[ii]
  go <- gt_gstudy(an, md, n_basis = "observed")
  list(gs = go, ratio = setNames(ratio, md$I), sparse = any(ratio < threshold),
       levels = paste(sprintf("%s = %.2f of %g", fd$name[ii], an$n_eff[ii], fd$n[ii]), collapse = ", "))
}

gt_warnings <- function(an, fac, md, ci = NULL) {
  w <- character(0); act <- which(an$active)
  neg <- names(an$srcs)[act][an$corr[act] < 0]
  if (length(neg)) w <- c(w, sprintf("Negative variance estimate(s) for %s. They are reported as estimated and treated as zero when error variances are formed; a negative value usually means the true component is near zero or the study is small.", paste(neg, collapse = ", ")))
  if (!isTRUE(an$unbalanced)) {
    low <- names(an$srcs)[act][an$df[act] < 5 & an$df[act] > 0]
    if (length(low)) w <- c(w, sprintf("Few degrees of freedom for %s (< 5): these components, and the coefficients that depend on them, are imprecise.", paste(low, collapse = ", ")))
  } else w <- c(w, sprintf("Unbalanced data: components were estimated by %s from %d of %d cells. Coefficients are given for the declared design and for the scores collected.%s%s", if (identical(an$method, "REML")) "restricted maximum likelihood (REML; estimates kept at zero or above)" else "Henderson's Method 1", an$n_obs, an$n_cells,
    { oc <- .gt_observed_coefs(an, md)
      if (is.null(oc)) "" else if (oc$sparse) sprintf(" Each level of %s was observed with far fewer levels than declared (harmonic means: %s). The coefficients for the declared design (relative %.3f, absolute %.3f) describe the mean over all declared levels, which no one received; report the coefficients for the scores collected: relative %.3f, absolute %.3f.",
              paste(fac$name[match(md$D, fac$letter)], collapse = " x "), oc$levels, gt_gstudy(an, md)$coef_rel, gt_gstudy(an, md)$coef_abs, oc$gs$coef_rel, oc$gs$coef_abs)
      else sprintf(" For the incomplete scores actually collected (harmonic means: %s), the relative and absolute coefficients are %.3f and %.3f.", oc$levels, oc$gs$coef_rel, oc$gs$coef_abs) },
    if (identical(an$method, "REML")) "" else " This estimator is slightly less efficient than REML."))
  if (!is.null(an$note)) w <- c(w, an$note)
  if (!is.null(ci) && fac$m > 1) {
    rs <- match(ci$facets, fac$letter); oth <- setdiff(which(is.infinite(fac$N)), rs)
    can <- oth[lengths(fac$nest[oth]) == 0 & fac$n[oth] >= 2]
    if (length(oth)) w <- c(w, paste0(sprintf("The bootstrap resampled only %s, so the sampling of %s is ignored and the interval, particularly for the absolute coefficient, is probably too narrow%s. ",
        paste(fac$name[rs], collapse = " and "), paste(fac$name[oth], collapse = " and "), if (length(rs) == 1) " (about 85% coverage in simulation)" else ""),
      if (length(can)) paste0(sprintf("To include it, type %s under Bootstrap in Advanced options.", paste(c(ci$facets, fac$letter[can]), collapse = "")),
        if (any(fac$n[can] < 5)) " With 2 to 4 levels, resampling them gave near-nominal coverage for the absolute coefficient and a conservative (too wide) interval for the relative one in simulation." else "")
      else "Nested facets cannot be resampled yet."))
  }
  w
}

# Self-contained R script that reproduces the analysis (run from the GTLab folder).
gt_script <- function(title, fac, md, an, lambda = NULL, opt_text = "", gfacets = character(0), means_sets = list(), ci_facets = NULL, version = if (exists("APP_VERSION")) APP_VERSION else "0.4.0") {
  q <- function(x) paste0("c(", paste(sprintf('"%s"', gsub('"', "'", x)), collapse = ", "), ")")
  id <- fac$letter; for (i in seq_len(fac$m)) if (length(fac$nest[[i]])) id[i] <- paste0(fac$letter[i], ":", paste(fac$nest[[i]], collapse = ""))
  nn <- function(x) paste0("c(", paste(ifelse(is.infinite(x), "Inf", format(x, trim = TRUE)), collapse = ", "), ")")
  L <- c(sprintf("# GTLab %s: script that reproduces the analysis \"%s\"", version, gsub('"', "'", title)),
         "# Run it from the GTLab folder (the one that contains the R/ directory).",
         "for (f in c(\"R/gtheory.R\", \"R/helpers.R\", \"R/agreement.R\")) source(f, encoding = \"UTF-8\")", "",
         "## 1. Design", sprintf("fac <- gt_facets(name = %s,", q(fac$name)), sprintf("                id   = %s,", q(id)),
         sprintf("                n    = %s,", nn(fac$n)), sprintf("                N    = %s)", nn(fac$N)),
         sprintf("md  <- gt_parse_measurement(\"%s/%s\", fac)", paste(md$D, collapse = ""), paste(md$I, collapse = "")), "")
  if (!is.null(an$arr)) {
    v <- as.vector(aperm(an$arr, rev(seq_along(dim(an$arr)))))      # first facet changes slowest
    L <- c(L, "## 2. Scores (first facet changes slowest, last facet fastest; NA = missing)", "scores <- c(")
    ch <- split(format(v, trim = TRUE, digits = 15), ceiling(seq_along(v) / 12))
    L <- c(L, paste0("  ", vapply(seq_along(ch), function(i) paste0(paste(ch[[i]], collapse = ", "), if (i < length(ch)) "," else ""), "")), ")",
           "y  <- gt_array_from_vector(scores, fac)", if (identical(an$method, "Henderson 1")) "an <- gt_analyze(fac, arr = y, missing = \"henderson\")" else "an <- gt_analyze(fac, arr = y)")
  } else {
    L <- c(L, "## 2. Sums of squares", sprintf("ss <- c(%s)", paste(sprintf("%s = %s", sprintf("`%s`", names(an$srcs)), format(an$SS, digits = 15, trim = TRUE)), collapse = ", ")),
           sprintf("df <- c(%s)", paste(sprintf("%s = %s", sprintf("`%s`", names(an$srcs)), format(an$df, trim = TRUE)), collapse = ", ")), "an <- gt_analyze(fac, ss = ss, df = df)")
  }
  ms <- if (length(means_sets)) paste0("list(", paste(vapply(means_sets, function(x) q(x), ""), collapse = ", "), ")") else "list()"
  L <- c(L, "", "## 3. Report (the same text the application prints)",
         sprintf("txt <- gt_report(\"%s\", fac, md, an, TRUE, TRUE, %s, %s, %s, %s)", gsub('"', "'", title),
                 if (is.null(lambda)) "NULL" else format(lambda), q(opt_text), if (length(gfacets)) q(gfacets) else "character(0)", ms),
         "cat(txt, sep = \"\\n\")", "gs <- gt_gstudy(an, md)")
  if (!is.null(ci_facets) && !is.null(an$arr))
    L <- c(L, "", "## 4. Bootstrap interval (95%, percentile)",
           "bf <- gt_boot_fun(fac, md, an)   # estimator used inside the resamples",
           sprintf("ci <- gt_ci(bf$fun, y, fac, md, B = 500, seed = 1, facets = %s)", q(ci_facets)), "print(ci$q)")
  L
}

# Estimator used inside the bootstrap. With missing scores REML is used in every resample when
# B resamples would take less than `budget` seconds; otherwise Henderson's Method 1 (closed form).
gt_boot_fun <- function(fac, md, an, B = 500, budget = 20) {
  est <- "anova"
  if (isTRUE(an$unbalanced)) {
    est <- "henderson"
    if (identical(an$method, "REML")) { t <- system.time(gt_analyze(fac, arr = an$arr, missing = "reml"))[["elapsed"]]; if (t * B <= budget) est <- "reml" }
  }
  miss <- if (est == "reml") "reml" else "henderson"
  list(fun = function(a) { g <- gt_gstudy(gt_analyze(fac, arr = a, missing = miss), md); c(g$coef_rel, g$coef_abs) }, estimator = est,
       note = if (isTRUE(an$unbalanced) && identical(an$method, "REML") && est == "henderson")
         "To keep the bootstrap fast, the resamples were estimated by Henderson's Method 1 rather than REML; the interval is approximate." else NULL)
}

# Deprecated names (before 0.4.0)
read_scores <- function(...) .gt_deprecated("read_scores", "gt_read_scores", ...)
read_ss <- function(...) .gt_deprecated("read_ss", "gt_read_ss", ...)
read_wide_file <- function(...) .gt_deprecated("read_wide_file", "gt_read_wide", ...)
wide_to_long <- function(...) .gt_deprecated("wide_to_long", "gt_wide_to_long", ...)
build_report <- function(...) .gt_deprecated("build_report", "gt_report", ...)
optimization_table <- function(...) .gt_deprecated("optimization_table", "gt_dstudy_table", ...)
plot_optimization <- function(...) .gt_deprecated("plot_optimization", "gt_plot_dstudy", ...)
interpret_results <- function(...) .gt_deprecated("interpret_results", "gt_interpret", ...)
