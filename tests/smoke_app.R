# Headless test of the Shiny server: Rscript tests/smoke_app.R   (from the GTLab folder)
suppressPackageStartupMessages(library(shiny))
app <- shinyAppFile("app.R")
fails <- 0; chk <- function(cond, msg) { cat(if (isTRUE(cond)) "PASS" else "FAIL", "-", msg, "\n"); if (!isTRUE(cond)) fails <<- fails + 1 }
ex <- list.dirs("examples", recursive = FALSE); ex <- ex[file.exists(file.path(ex, "setup.txt"))]
long_csv <- function(fac, v) { g <- expand.grid(rev(lapply(fac$n, seq_len)), KEEP.OUT.ATTRS = FALSE); g <- g[, rev(seq_len(ncol(g))), drop = FALSE]
  names(g) <- fac$letter; g$score <- v; c(paste(c(fac$letter, "score"), collapse = ","), do.call(paste, c(g, sep = ","))) }
testServer(app, {
  ## 1. every bundled example, with every option the example sets
  for (d in ex) {
    session$setInputs(example = d, load_example = runif(1))
    session$setInputs(dtype = "raw", allow_missing = any(readLines(file.path(d, "data.txt")) == "NA"), do_ci = TRUE, ci_facets = "", run = runif(1))
    r <- result()
    chk(is.null(r$error) && is.finite(r$gs$coef_rel) && nchar(r$apa) > 100 && length(r$script) > 10, paste("example", basename(d)))
  }
  session$setInputs(example = ex[grepl("^14", basename(ex))], load_example = runif(1)); session$setInputs(run = runif(1)); r <- result()
  chk(isTRUE(input$allow_missing) && isTRUE(r$oc$sparse) && grepl("scores collected", r$apa), "sparse real example: missing box ticked, collected-score coefficients reported")
  ## 2. downloads of the last example
  f <- output$dl; chk(file.exists(f) && any(grepl("Coef_G", readLines(f))), "report download")
  f <- output$dl_apa; chk(file.exists(f) && any(grepl("APA", readLines(f))), "APA paragraph download")
  f <- output$dl_script; e <- new.env(); out <- capture.output(sys.source(f, envir = e))
  chk(any(grepl("Coef_G", out)), "downloaded R script runs")
  ## 3. long CSV with missing scores (crossed 3-facet example), REML and Henderson
  session$setInputs(example = ex[grepl("^09", basename(ex))], load_example = runif(1)); fac <- design_fac()
  set.seed(1); v <- round(rnorm(prod(fac$n), 5, 1), 2); v[sample(length(v), 30)] <- NA; v[1:prod(fac$n[-1])] <- NA   # also one person with no score at all
  rv$lines <- long_csv(fac, ifelse(is.na(v), "", v))
  session$setInputs(dtype = "raw", allow_missing = FALSE); chk(data_check()$state == "bad", "missing scores refused unless ticked")
  for (mm in c("reml", "henderson")) {
    session$setInputs(allow_missing = TRUE, miss_method = mm, gfac = "I", run2 = runif(1)); r <- result()
    chk(is.null(r$error) && identical(r$an$method, if (mm == "reml") "REML" else "Henderson 1") && is.finite(r$gs$coef_abs), paste("missing scores,", mm))
    chk(!is.null(r$ci), paste("bootstrap interval with missing scores,", mm, if (!is.null(r$ci)) paste("(", r$ci$estimator, ")")))
  }
  ## 4. nested design with missing scores
  session$setInputs(example = ex[grepl("^11", basename(ex))], load_example = runif(1)); fac <- design_fac()
  set.seed(2); v <- round(rnorm(prod(fac$n), 5, 1), 2); v[sample(length(v), 25)] <- NA
  rv$lines <- long_csv(fac, ifelse(is.na(v), "", v)); session$setInputs(dtype = "raw", allow_missing = TRUE, miss_method = "reml", run2 = runif(1)); r <- result()
  chk(is.null(r$error) && isTRUE(r$an$unbalanced), "nested design with missing scores")
  ## 5. fixed facet with missing scores: a clear message, no crash
  session$setInputs(example = ex[grepl("^10", basename(ex))], load_example = runif(1)); fac <- design_fac()
  v <- round(rnorm(prod(fac$n), 5, 1), 2); v[3] <- NA; rv$lines <- long_csv(fac, ifelse(is.na(v), "", v))
  session$setInputs(dtype = "raw", allow_missing = TRUE, run2 = runif(1)); r <- result()
  chk(!is.null(r$error) && grepl("random", r$error), "fixed facet + missing scores gives a message")
  ## 6. wide tables (3 files) with a blank cell
  session$setInputs(example = ex[grepl("^09", basename(ex))], load_example = runif(1)); fac <- design_fac()
  td <- tempfile(); dir.create(td); fl <- character(0)
  for (k in seq_len(fac$n[3])) { m <- matrix(round(rnorm(fac$n[1] * fac$n[2], 5), 1), fac$n[1]); if (k == 1) m[2, 3] <- NA
    fl[k] <- file.path(td, sprintf("occ_%d.csv", k)); write.table(m, fl[k], sep = ",", row.names = FALSE, col.names = FALSE, na = "") }
  rv$wide <- data.frame(name = basename(fl), datapath = fl); session$setInputs(dtype = "wide", allow_missing = FALSE)
  chk(data_check()$state == "bad", "wide table with blank cell refused unless ticked")
  session$setInputs(allow_missing = TRUE, run2 = runif(1)); r <- result(); chk(is.null(r$error) && isTRUE(r$an$unbalanced), "wide tables with a blank cell")
  ## 7. sums of squares
  rv$lines <- c("R;10;3", "C;16;4", "RC;30;12")
  session$setInputs(example = "", own = runif(1))
  fac <- design_fac(); md <- measurement()
  if (!inherits(fac, "error") && fac$m == 2) {
    session$setInputs(dtype = "ss"); rv$lines <- c(paste0(fac$letter[1], ";10;", fac$n[1] - 1), paste0(fac$letter[2], ";16;", fac$n[2] - 1), paste0(paste(fac$letter, collapse = ""), ";30;", (fac$n[1] - 1) * (fac$n[2] - 1)))
    session$setInputs(run2 = runif(1)); r <- result(); chk(is.null(r$error) && is.finite(r$gs$coef_rel) && is.null(r$ci), "sums-of-squares route")
  }
  ## 8. Grok without a key: message, no crash
  Sys.unsetenv(c("XAI_API_KEY", "GTLAB_AI_KEY", "GROQ_API_KEY"))
  for (pv in c("groq", "worker", "grok")) { session$setInputs(ai_provider = pv, xai_key = "", grok_go = runif(1)); chk(!is.null(rv$grok$error), paste(pv, "without a key gives a message")) }
})
cat(if (fails) sprintf("\n%d app check(s) FAILED\n", fails) else "\nAll app checks passed.\n"); if (fails) quit(status = 1)
