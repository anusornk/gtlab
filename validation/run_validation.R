# GTLab validation kit -- step 1.  Run from the GTLab folder:  Rscript validation/run_validation.R
# Runs the 12 bundled examples and writes
#   validation/gtlab_results.csv      what GTLab computes (variance components, Coef_G)
#   validation/reference_template.csv the same rows with EMPTY reference columns to fill in
# Step 2: run the same designs in EduG 6.1 (Windows) and/or urGENOVA / GENOVA / R 'gtheory',
# type their numbers into reference_template.csv, save it as validation/reference_filled.csv,
# then run  Rscript validation/compare.R
for (f in c("R/gtheory.R", "R/helpers.R", "R/agreement.R")) source(f, encoding = "UTF-8")
read_setup <- function(dir) { kv <- strsplit(readLines(file.path(dir, "setup.txt"), warn = FALSE, encoding = "UTF-8"), "=", fixed = TRUE)
  setNames(lapply(kv, function(x) paste(x[-1], collapse = "=")), vapply(kv, `[`, "", 1)) }
dirs <- list.dirs("examples", recursive = FALSE); dirs <- dirs[file.exists(file.path(dirs, "setup.txt"))]
rows <- list()
for (d in dirs) {
  s <- read_setup(d); fac <- .gt_parse_design_text(gsub("|", "\n", s$design, fixed = TRUE)); md <- gt_parse_measurement(s$meas, fac)
  arr <- gt_read_scores(readLines(file.path(d, "data.txt"), warn = FALSE), fac)
  an <- gt_analyze(fac, arr = arr); gs <- gt_gstudy(an, md)
  nm <- names(an$srcs)
  rows[[length(rows) + 1]] <- data.frame(example = basename(d), design = gsub("|", " ; ", s$design, fixed = TRUE), measurement = s$meas,
    source = nm, SS = an$SS, df = an$df, MS = an$MS, var_random = an$rand, var_corrected = an$corr,
    coef_rel = gs$coef_rel, coef_abs = gs$coef_abs, stringsAsFactors = FALSE)
}
res <- do.call(rbind, rows); rownames(res) <- NULL
dir.create("validation", showWarnings = FALSE)
utils::write.csv(res, "validation/gtlab_results.csv", row.names = FALSE)
tmpl <- res[, c("example", "design", "measurement", "source")]
tmpl$ref_program <- ""; tmpl$ref_SS <- NA; tmpl$ref_MS <- NA; tmpl$ref_var_random <- NA; tmpl$ref_var_corrected <- NA
tmpl$ref_coef_rel <- NA; tmpl$ref_coef_abs <- NA
utils::write.csv(tmpl, "validation/reference_template.csv", row.names = FALSE)
cat(sprintf("Wrote %d rows for %d examples to validation/gtlab_results.csv and validation/reference_template.csv\n", nrow(res), length(dirs)))
