# GTLab cross-program comparison -- step 1: build the common data sets and the input files
# for GENOVA, urGENOVA, GeneralizIT, lme4 and gtheory-app.
# Run from the GTLab folder:  Rscript validation/programs/01_make_inputs.R
# Writes validation/programs/data/<id>.csv (long format), <id>_genova.cc and <id>_urgenova.cc,
# and validation/programs/datasets.rds (the list of data sets, used by step 3).

for (f in c("gtheory", "helpers")) source(file.path("R", paste0(f, ".R")), encoding = "UTF-8")
out <- file.path("validation", "programs", "data"); dir.create(out, recursive = TRUE, showWarnings = FALSE)

read_setup <- function(dir) {
  s <- readLines(file.path("examples", dir, "setup.txt"), encoding = "UTF-8")
  kv <- setNames(sub("^[^=]*=", "", s), sub("=.*$", "", s))
  rows <- strsplit(strsplit(kv[["design"]], "|", fixed = TRUE)[[1]], ";", fixed = TRUE)
  N <- sapply(rows, function(r) if (toupper(r[4]) == "INF") Inf else as.numeric(r[4]))
  fac <- gt_facets(sapply(rows, `[`, 1), sapply(rows, `[`, 2), as.integer(sapply(rows, `[`, 3)), N)
  list(fac = fac, meas = kv[["meas"]],
       y = gt_array_from_vector(as.numeric(readLines(file.path("examples", dir, "data.txt"))), fac))
}

# Data sets: built-in examples (complete data) and versions with scores deleted at random.
spec <- list(
  list(id = "B4_Trandom", ex = "02_Brennan4_Px(R-in-T)_T-random", miss = 0),
  list(id = "B4_Tfixed",  ex = "01_Brennan4_Px(R-in-T)_T-fixed",  miss = 0),
  list(id = "PIO_random", ex = "09_Primer-style_PxIxO_random",    miss = 0),
  list(id = "PIO_Ofixed", ex = "10_Primer-style_PxIxO_O-fixed",   miss = 0),
  list(id = "P_IinO",     ex = "11_Primer-style_Px(I-in-O)",      miss = 0),
  list(id = "PinS_I",     ex = "12_Primer-style_(P-in-S)xI_schools", miss = 0),
  list(id = "PIO_miss10", ex = "09_Primer-style_PxIxO_random",    miss = 24, seed = 2026),  # as in Section 4.3
  list(id = "PIO_miss30", ex = "09_Primer-style_PxIxO_random",    miss = 72, seed = 2027),
  list(id = "P_IinO_miss20", ex = "11_Primer-style_Px(I-in-O)",   miss = 40, seed = 2028),
  list(id = "PinS_I_miss20", ex = "12_Primer-style_(P-in-S)xI_schools", miss = 48, seed = 2029))

# Every level of every facet (and every nested cell) must keep at least one score.
ok_pattern <- function(y, fac) {
  for (k in seq_len(fac$m)) if (any(apply(!is.na(y), k, sum) == 0)) return(FALSE)
  TRUE
}

ds <- list()
for (s in spec) {
  e <- read_setup(s$ex); y <- e$y
  if (s$miss > 0) {
    set.seed(s$seed)
    repeat { ym <- y; ym[sample(length(ym), s$miss)] <- NA; if (ok_pattern(ym, e$fac)) break }
    y <- ym
  }
  ds[[s$id]] <- list(id = s$id, example = s$ex, fac = e$fac, meas = e$meas, y = y, n_missing = sum(is.na(y)))
}
saveRDS(ds, file.path("validation", "programs", "datasets.rds"))

# ---- writers -----------------------------------------------------------------
# All programs read the scores in the same order: first facet slowest, last facet fastest.
src_name <- function(fac, letters) {           # GENOVA/urGENOVA effect name, e.g. "R:T", "PI:O"
  k <- match(letters, fac$letter)
  nest <- unique(unlist(fac$nest[k])); prim <- setdiff(letters, nest)
  prim <- prim[order(match(prim, fac$letter))]; nest <- nest[order(match(nest, fac$letter))]
  paste0(paste(prim, collapse = ""), if (length(nest)) paste0(":", paste(nest, collapse = "")) else "")
}
facet_effect <- function(fac, k) src_name(fac, c(fac$letter[k], fac$nest[[k]]))
vec <- function(y) as.vector(aperm(y, rev(seq_along(dim(y)))))

write_long <- function(d) {
  fac <- d$fac; g <- expand.grid(lapply(fac$n, seq_len)); names(g) <- fac$letter
  g$score <- d$y[as.matrix(g)]
  g <- g[!is.na(g$score), ]
  # nested facets get labels that are unique across their parents (needed by lme4 and GeneralizIT)
  for (k in seq_len(fac$m)) if (length(fac$nest[[k]])) {
    par <- fac$nest[[k]]
    g[[fac$letter[k]]] <- do.call(paste, c(lapply(par, function(p) paste0(p, g[[p]])), list(paste0(fac$letter[k], g[[fac$letter[k]]]), sep = "_")))
  }
  utils::write.csv(g, file.path(out, paste0(d$id, ".csv")), row.names = FALSE)
}

# GENOVA (balanced data only): G study with all facets random, then one D study at the observed
# sample sizes with the declared universe sizes (N = n for a fixed facet).
write_genova <- function(d) {
  fac <- d$fac; md <- gt_parse_measurement(d$meas, fac)
  obj <- strsplit(sub("/.*$", "", d$meas), "")[[1]]
  obj_in <- obj[which.max(lengths(fac$nest[match(obj, fac$letter)]))]
  L <- c(sprintf("GSTUDY      %s", d$id), "OPTIONS     RECORDS 1")
  for (k in seq_len(fac$m))
    L <- c(L, sprintf("EFFECT      %s %s %d 0", if (k == 1) "*" else "+", facet_effect(fac, k), fac$n[k]))
  L <- c(L, "FORMAT      (8F12.5)", "PROCESS")
  v <- vec(d$y); per <- prod(fac$n[-1])
  for (p in seq_len(fac$n[1])) {
    x <- v[(p - 1) * per + seq_len(per)]
    for (st in seq(1, per, by = 8)) L <- c(L, paste(sprintf("%12.5f", x[st:min(per, st + 7)]), collapse = ""))
  }
  L <- c(L, sprintf("DSTUDY      %s observed sizes", d$id))
  for (k in seq_len(fac$m)) {
    nm <- facet_effect(fac, k)
    # GENOVA takes one object of measurement: the innermost differentiation facet (e.g. P:S for "SP/I")
    if (fac$letter[k] %in% obj && fac$letter[k] == obj_in) L <- c(L, sprintf("DEFFECT     $ %s", nm))
    else if (fac$letter[k] %in% obj) L <- c(L, sprintf("DEFFECT       %s %d", nm, fac$n[k]))
    else L <- c(L, sprintf("DEFFECT       %s %d%s", nm, fac$n[k],
                           if (is.finite(fac$N[k])) sprintf(" / %d", as.integer(fac$N[k])) else ""))
  }
  writeLines(c(L, "ENDDSTUDY", "FINISH"), file.path(out, paste0(d$id, "_genova.cc")), sep = "\r\n")
}

# urGENOVA (random effects; balanced or with empty cells): missing scores are declared with a
# replication effect x nested in the highest-order cell (urGENOVA manual, Tables 8 and 9).
write_urgenova <- function(d) {
  fac <- d$fac
  L <- c(sprintf("GSTUDY   %s", d$id), sprintf("OPTIONS  NREC 1 \"%s.out\" EMS", d$id))
  for (k in seq_len(fac$m)) {
    nm <- tolower(facet_effect(fac, k)); np <- if (length(fac$nest[[k]])) prod(fac$n[match(fac$nest[[k]], fac$letter)]) else 1
    L <- c(L, sprintf("EFFECT %s %s %s", if (k == 1) "*" else " ", nm, paste(rep(fac$n[k], np), collapse = " ")))
  }
  v <- vec(d$y); per <- prod(fac$n[-1])
  if (anyNA(v)) {
    top <- tolower(src_name(fac, fac$letter))
    pat <- ifelse(is.na(v), 0L, 1L)
    L <- c(L, sprintf("EFFECT   x:%s", top))
    for (p in seq_len(fac$n[1])) L <- c(L, paste("        ", paste(pat[(p - 1) * per + seq_len(per)], collapse = " ")))
  }
  L <- c(L, "FORMAT   0 0", "PROCESS")
  for (p in seq_len(fac$n[1])) {
    x <- v[(p - 1) * per + seq_len(per)]; x <- x[!is.na(x)]
    L <- c(L, paste(sprintf("%.5f", x), collapse = " "))
  }
  writeLines(L, file.path(out, paste0(d$id, "_urgenova.cc")), sep = "\r\n")   # DOS line ends: urGENOVA needs them
}

for (d in ds) {
  write_long(d)
  write_urgenova(d)
  if (!anyNA(d$y)) write_genova(d)
  cat(sprintf("%-15s %-34s missing %3d of %3d\n", d$id, paste(d$fac$letter, collapse = "x"), d$n_missing, length(d$y)))
}
