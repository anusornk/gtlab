# GTLab validation kit -- step 2.  Rscript validation/compare.R [tolerance, default 0.0005]
# Reads validation/reference_filled.csv (the template with the reference program's numbers typed in;
# leave a cell empty to skip it) and compares it with GTLab.  Prints the largest differences and PASS/FAIL.
a1 <- commandArgs(TRUE)[1]; tol <- if (is.na(a1)) 0.0005 else as.numeric(a1)
g <- utils::read.csv("validation/gtlab_results.csv", stringsAsFactors = FALSE)
r <- utils::read.csv("validation/reference_filled.csv", stringsAsFactors = FALSE)
m <- merge(g, r[, c("example", "source", grep("^ref_", names(r), value = TRUE))], by = c("example", "source"))
pairs <- c(SS = "ref_SS", MS = "ref_MS", var_random = "ref_var_random", var_corrected = "ref_var_corrected", coef_rel = "ref_coef_rel", coef_abs = "ref_coef_abs")
bad <- 0; n <- 0
for (k in names(pairs)) { ref <- suppressWarnings(as.numeric(m[[pairs[[k]]]])); i <- which(!is.na(ref)); if (!length(i)) next
  d <- abs(m[[k]][i] - ref[i]); n <- n + length(i)
  cat(sprintf("%-14s %3d values compared, max |difference| = %.6f\n", k, length(i), max(d)))
  w <- which(d > tol); bad <- bad + length(w)
  for (j in w) cat(sprintf("   DIFF  %s / %s: GTLab %.5f vs reference %.5f\n", m$example[i[j]], m$source[i[j]], m[[k]][i[j]], ref[i[j]])) }
cat(sprintf("\n%d values compared, %d outside tolerance %.4f -> %s\n", n, bad, tol, if (n && !bad) "PASS" else if (!n) "nothing to compare" else "FAIL"))
