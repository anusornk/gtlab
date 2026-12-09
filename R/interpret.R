# =============================================================================
# interpret.R -- APA 7 style write-up of a G study
#   gt_apa_facts()     : the numbers, as plain text (what any write-up may use)
#   gt_apa_results()   : a deterministic APA 7 Results paragraph (offline, reproducible)
#   gt_grok_interpret(): optional rewording by an xAI Grok model (user's own API key;
#                     only the aggregate facts are sent, never the scores)
#   gt_check_numbers() : flags numbers in a generated text that are not in the facts
# =============================================================================

.gt_apa_r <- function(x, d = 2) {          # statistics bounded by 1: no leading zero (APA 7, 6.36)
  s <- formatC(x, format = "f", digits = d); sub("^(-?)0\\.", "\\1.", s)
}
.gt_apa_v <- function(x, d = 3) formatC(x, format = "f", digits = d)
.gt_src_name <- function(src, fac) {
  a <- strsplit(sub(":.*", "", src), "")[[1]]; b <- if (grepl(":", src)) strsplit(sub(".*:", "", src), "")[[1]] else character(0)
  nm <- function(l) fac$name[match(l, fac$letter)]
  out <- paste(nm(a), collapse = " × ")
  if (length(b)) out <- paste0(out, " within ", paste(nm(b), collapse = " × "))
  out
}
.gt_status <- function(fac, i) if (is.infinite(fac$N[i])) "random" else if (fac$N[i] == fac$n[i]) "fixed" else sprintf("finite, %g of %g levels", fac$n[i], fac$N[i])

.gt_apa_design_phrase <- function(fac) {
  parts <- vapply(seq_len(fac$m), function(i) {
    nest <- fac$nest[[i]]
    sprintf("%s (%g levels%s, %s)", fac$name[i], fac$n[i],
            if (length(nest)) paste0(" within each level of ", paste(fac$name[match(nest, fac$letter)], collapse = " \u00d7 ")) else "", .gt_status(fac, i))
  }, "")
  paste(parts, collapse = ", ")
}

.gt_apa_estimator <- function(an) {
  if (!isTRUE(an$unbalanced)) "the analysis of variance method (equating mean squares to their expectations)"
  else if (identical(an$method, "REML")) "restricted maximum likelihood (REML)"
  else "Henderson's (1953) Method 1"
}

gt_apa_facts <- function(fac, md, an, gs, ci = NULL, phi = NULL, ag = NULL, warn = character(0)) {
  act <- which(an$active); v <- pmax(0, an$corr[act]); tot <- sum(v)
  srcs <- names(an$srcs)[act]
  fn <- if (isTRUE(an$unbalanced)) an$fac_declared else fac
  nested <- any(lengths(fn$nest) > 0)
  L <- c(sprintf("OBJECT OF MEASUREMENT: %s. The coefficients describe how reliably %s are distinguished%s.", paste(fac$name[match(md$D, fac$letter)], collapse = " \u00d7 "),
           paste(fac$name[match(md$D, fac$letter)], collapse = " \u00d7 "), if (!identical(md$D, fac$letter[1])) sprintf(" (not %s)", fac$name[1]) else ""),
         sprintf("Design type: %s.", if (nested) "partly nested (at least one facet is nested; do NOT call it fully crossed)" else "fully crossed"),
         "Design facets (name, label, levels, status):",
         paste0("- ", vapply(seq_len(fn$m), function(i) sprintf("%s (%s): %g levels%s, %s", fn$name[i], fn$letter[i], fn$n[i],
           if (length(fn$nest[[i]])) paste0(" nested in ", paste(fn$nest[[i]], collapse = "")) else "", .gt_status(fn, i)), "")),
         sprintf("Object(s) of measurement: %s. Facets of generalization: %s.", paste(fac$name[match(md$D, fac$letter)], collapse = ", "),
                 if (length(md$I)) paste(fac$name[match(md$I, fac$letter)], collapse = ", ") else "none"),
         sprintf("Estimator: %s.%s", .gt_apa_estimator(an), if (isTRUE(an$unbalanced)) sprintf(" Observed scores: %d of %d.", an$n_obs, an$n_cells) else sprintf(" Scores: %d.", prod(fac$n))),
         "Variance components (estimate; percent of the total of non-negative components):",
         paste0("- ", vapply(seq_along(act), function(k) sprintf("%s [%s]: %s; %.1f%%", .gt_src_name(srcs[k], fac), srcs[k], .gt_apa_v(an$corr[act[k]]), if (tot > 0) 100 * v[k] / tot else 0), "")),
         sprintf("Universe-score variance = %s; relative error variance = %s; absolute error variance = %s.", .gt_apa_v(gs$var_true), .gt_apa_v(gs$var_rel), .gt_apa_v(gs$var_abs)),
         sprintf("Generalizability coefficient (relative, E rho^2) = %s; dependability coefficient (absolute, Phi) = %s.", .gt_apa_r(gs$coef_rel), .gt_apa_r(gs$coef_abs)))
  oc <- .gt_observed_coefs(an, md)
  if (!is.null(oc)) L <- c(L, sprintf("The coefficients above are for the declared design. For the incomplete scores collected (harmonic means: %s): relative = %s; absolute = %s.%s",
       oc$levels, .gt_apa_r(oc$gs$coef_rel), .gt_apa_r(oc$gs$coef_abs), if (oc$sparse) " The levels observed per object are far fewer than declared, so the coefficients for the scores collected are the ones that describe the reported scores." else ""))
  if (!is.null(ci)) L <- c(L, sprintf("95%% bootstrap percentile intervals (%d resamples of %s): relative [%s, %s]; absolute [%s, %s].",
       ci$B, paste(fac$name[match(ci$facets, fac$letter)], collapse = " and "), .gt_apa_r(ci$q[1, 1]), .gt_apa_r(ci$q[2, 1]), .gt_apa_r(ci$q[1, 2]), .gt_apa_r(ci$q[2, 2])))
  if (!is.null(phi)) L <- c(L, sprintf("Phi(lambda) for cut score %s = %s.", format(phi$lambda), .gt_apa_r(phi$value)))
  if (!is.null(ag)) L <- c(L, sprintf("Agreement between %s (%d): mean inter-rater correlation = %s; ICC(2,1) = %s; ICC(2,k) = %s%s.",
       ag$rater, ag$k, .gt_apa_r(ag$mean_r), .gt_apa_r(ag$icc[[1]]), .gt_apa_r(ag$icc[[2]]), if (!is.null(ag$kappa)) paste0("; quadratic weighted kappa = ", .gt_apa_r(ag$kappa)) else ""))
  if (length(warn)) L <- c(L, "Cautions:", paste0("- ", warn))
  paste(L, collapse = "\n")
}

gt_apa_results <- function(fac, md, an, gs, ci = NULL, phi = NULL, ag = NULL) {
  if (is.na(gs$coef_rel)) return("Reliability coefficients are not defined because no object of measurement was chosen.")
  fn <- if (isTRUE(an$unbalanced)) an$fac_declared else fac
  act <- which(an$active); v <- pmax(0, an$corr[act]); tot <- sum(v); srcs <- names(an$srcs)[act]
  D <- paste(fac$name[match(md$D, fac$letter)], collapse = " × ")
  st <- vapply(seq_len(fn$m), function(i) sprintf("%s %s", tolower(.gt_status(fn, i)), fn$name[i]), "")
  s1 <- sprintf("A generalizability study was conducted with %s as the object of measurement and %s as facet%s of the measurement procedure. The design comprised %s. Variance components were estimated by %s%s.",
    D, if (length(md$I)) paste(fac$name[match(md$I, fac$letter)], collapse = " and ") else "no facet", if (length(md$I) > 1) "s" else "",
    .gt_apa_design_phrase(fn), .gt_apa_estimator(an),
    if (isTRUE(an$unbalanced)) sprintf(" from the %d observed scores (%d of %d cells were empty)", an$n_obs, an$n_cells - an$n_obs, an$n_cells) else "")
  iu <- which(vapply(an$srcs[act], function(s) all(s$K %in% md$D), TRUE))
  ord <- order(-v); rest <- setdiff(ord, iu); top <- rest[seq_len(min(2, length(rest)))]; top <- top[v[top] > 0]
  s2 <- sprintf(" Universe-score variance for %s was %s, %.1f%% of the total variance.", D, .gt_apa_v(gs$var_true), if (tot > 0) 100 * gs$var_true / tot else 0)
  if (length(top) && tot > 0) s2 <- paste0(s2, sprintf(" The largest other component%s %s.", if (length(top) > 1) "s were" else " was",
      paste(vapply(top, function(k) if (k == length(act)) sprintf("the residual (%s, confounded with random error; %.1f%%)", .gt_src_name(srcs[k], fac), 100 * v[k] / tot) else sprintf("%s (%.1f%%)", .gt_src_name(srcs[k], fac), 100 * v[k] / tot), ""), collapse = " and ")))
  neg <- srcs[an$corr[act] < 0]
  if (length(neg)) s2 <- paste0(s2, sprintf(" The negative estimate%s for %s %s set to zero when error variances were formed.",
      if (length(neg) > 1) "s" else "", paste(vapply(neg, .gt_src_name, "", fac = fac), collapse = " and "), if (length(neg) > 1) "were" else "was"))
  cit <- function(j) if (is.null(ci)) "" else sprintf(", 95%% CI [%s, %s],", .gt_apa_r(ci$q[1, j]), .gt_apa_r(ci$q[2, j]))
  meets <- c(gs$coef_rel, gs$coef_abs) >= .80
  bench <- if (all(meets)) "Both coefficients met the conventional .80 benchmark." else if (!any(meets)) "Both coefficients fell below the conventional .80 benchmark."
    else if (meets[1]) "The generalizability coefficient met the conventional .80 benchmark, whereas the dependability coefficient did not."
    else "The dependability coefficient met the conventional .80 benchmark, whereas the generalizability coefficient did not."
  s3 <- sprintf(" The generalizability coefficient was E\u03c1\u00b2 = %s%s and the dependability coefficient was \u03a6 = %s%s. %s",
    .gt_apa_r(gs$coef_rel), sub(",$", "", cit(1)), .gt_apa_r(gs$coef_abs), sub(",$", "", cit(2)), bench)
  s3 <- sub("(CI \\[[^]]*\\]) and the dependability", "\\1, and the dependability", s3)
  if (!is.null(ci)) {
    s3 <- paste0(s3, sprintf(" The intervals are bootstrap percentile intervals from %d resamples of %s", ci$B, paste(fac$name[match(ci$facets, fac$letter)], collapse = " and ")))
    oth <- setdiff(which(is.infinite(fn$N)), match(ci$facets, fac$letter))
    s3 <- paste0(s3, if (length(oth)) sprintf("; because %s %s not resampled, the intervals, particularly that for \u03a6, are likely too narrow.", paste(fac$name[oth], collapse = " and "), if (length(oth) > 1) "were" else "was") else ".")
  }
  low <- if (!isTRUE(an$unbalanced)) srcs[an$df[act] > 0 & an$df[act] < 5] else character(0)
  low <- low[nchar(low) == 1]
  if (length(low)) s3 <- paste0(s3, sprintf(" With only %s, the estimates involving %s are imprecise.",
      paste(vapply(low, function(l) sprintf("%g levels of %s", fn$n[match(l, fn$letter)], fn$name[match(l, fn$letter)]), ""), collapse = " and "),
      paste(fac$name[match(low, fac$letter)], collapse = " and ")))
  oc <- .gt_observed_coefs(an, md)
  if (!is.null(oc)) {
    unit <- sprintf("each level of %s", paste(fac$name[match(md$D, fac$letter)], collapse = " \u00d7 "))
    if (oc$sparse) {
      mo <- c(oc$gs$coef_rel, oc$gs$coef_abs) >= .80
      bo <- if (all(mo)) "Both met the conventional .80 benchmark." else if (!any(mo)) "Both fell below the conventional .80 benchmark."
        else if (mo[1]) "The generalizability coefficient met the conventional .80 benchmark, whereas the dependability coefficient did not."
        else "The dependability coefficient met the conventional .80 benchmark, whereas the generalizability coefficient did not."
      s3 <- sprintf(" Because %s was observed with far fewer levels than declared (harmonic means: %s), reliability is reported for the scores collected: E\u03c1\u00b2 = %s and \u03a6 = %s. %s For the declared design, the mean over all levels that no one received, the coefficients would be E\u03c1\u00b2 = %s%s and \u03a6 = %s%s.",
        unit, oc$levels, .gt_apa_r(oc$gs$coef_rel), .gt_apa_r(oc$gs$coef_abs), bo,
        .gt_apa_r(gs$coef_rel), sub(",$", "", cit(1)), .gt_apa_r(gs$coef_abs), sub(",$", "", cit(2)))
      if (!is.null(ci)) s3 <- paste0(s3, sprintf(" The intervals, bootstrap percentile intervals from %d resamples of %s, are for the declared design.", ci$B, paste(fac$name[match(ci$facets, fac$letter)], collapse = " and ")))
    } else s3 <- paste0(s3, sprintf(" These coefficients are for the declared design; for the incomplete scores collected (harmonic means: %s), E\u03c1\u00b2 = %s and \u03a6 = %s.",
              oc$levels, .gt_apa_r(oc$gs$coef_rel), .gt_apa_r(oc$gs$coef_abs)))
  }
  s4 <- if (!is.null(phi)) sprintf(" For a cut score of %s, Φ(λ) = %s.", format(phi$lambda), .gt_apa_r(phi$value)) else ""
  s5 <- if (!is.null(ag)) sprintf(" Across the %d %s, the mean inter-rater correlation was %s, ICC(2,1) = %s, and ICC(2,%d) = %s%s.",
    ag$k, ag$rater, .gt_apa_r(ag$mean_r), .gt_apa_r(ag$icc[[1]]), ag$k, .gt_apa_r(ag$icc[[2]]), if (!is.null(ag$kappa)) sprintf("; quadratic weighted κ = %s", .gt_apa_r(ag$kappa)) else "") else ""
  paste0(s1, s2, s3, s4, s5)
}

# ---- optional: Grok (xAI) rewording ------------------------------------------
GROK_URL <- "https://api.x.ai/v1/chat/completions"
GROK_MODEL <- "grok-4.7"

.gt_llm_prompt <- function(facts, language = c("English", "Thai")) {
  language <- match.arg(language)
  sys <- paste("You are an expert in generalizability theory and APA 7 reporting.",
    "Write the Results paragraph(s) of a journal article from the facts provided, following APA Publication Manual (7th ed.) style:",
    "report statistics that cannot exceed 1 without a leading zero and to two decimals, give confidence intervals in brackets,",
    "name the design, estimator, the main variance components with percentages, E rho^2 and Phi, and a cautious interpretation against the .80 benchmark.",
    "Use ONLY numbers that appear in the facts; never invent, round differently, or add references, sample descriptions, or p values.",
    "Begin by stating the object of measurement exactly as given in the facts, and never describe the design as fully crossed if the facts say it is nested.",
    "Write variance components as sigma-squared with the effect in parentheses, e.g. \u03c3\u00b2(P) = 0.66; variances and error variances keep the leading zero (0.24), only coefficients bounded by 1 drop it (.83).",
    "Copy percentages with the decimals given and without a space (15.4%, 95% CI). Call the highest-order interaction the residual, confounded with random error.",
    "Mention every caution listed. Do not use headings or bullet points.",
    if (language == "Thai") "Write in formal academic Thai, keeping statistical symbols and English technical terms in parentheses on first use." else "Write in English.")
  list(list(role = "system", content = sys), list(role = "user", content = paste("Facts:\n", facts)))
}

.gt_llm_post <- function(body_json, key, url = GROK_URL, timeout = 120) {
  if (requireNamespace("curl", quietly = TRUE)) {
    h <- curl::new_handle(); curl::handle_setopt(h, postfields = body_json, timeout = timeout)
    curl::handle_setheaders(h, "Content-Type" = "application/json", "Authorization" = paste("Bearer", key))
    r <- curl::curl_fetch_memory(url, handle = h)
    return(list(status = r$status_code, text = rawToChar(r$content)))
  }
  if (!nzchar(Sys.which("curl"))) stop("Neither the R package 'curl' nor the curl program is available.")
  bf <- tempfile(); hf <- tempfile(); on.exit(unlink(c(bf, hf)), add = TRUE)
  writeLines(body_json, bf, useBytes = TRUE)
  writeLines(c(paste("Authorization: Bearer", key), "Content-Type: application/json"), hf); Sys.chmod(hf, "0600")
  out <- suppressWarnings(system2("curl", c("-sS", "-X", "POST", shQuote(url), "-H", shQuote(paste0("@", hf)),
                         "--data-binary", shQuote(paste0("@", bf)), "--max-time", timeout, "-w", shQuote("\n%{http_code}")), stdout = TRUE, stderr = TRUE))
  n <- length(out); list(status = suppressWarnings(as.integer(out[n])), text = paste(out[-n], collapse = "\n"))
}

# OpenAI-compatible providers. Groq (free tier, inputs not used for training) is the default.
LLM_PROVIDERS <- list(
  groq = list(label = "Groq (free tier; your own API key)", url = "https://api.groq.com/openai/v1/chat/completions", model = "openai/gpt-oss-120b", env = "GROQ_API_KEY",
              extra = list(max_completion_tokens = 2048, reasoning_effort = "medium")),
  grok = list(label = "Grok (xAI; your own API key)", url = GROK_URL, model = GROK_MODEL, env = "XAI_API_KEY"))

gt_llm_interpret <- function(facts, provider = "groq", key = NULL, model = NULL, language = "English", post = NULL) {
  pv <- LLM_PROVIDERS[[provider]]; if (is.null(pv)) stop("Unknown AI provider: ", provider)
  if (is.null(key) || !nzchar(key)) key <- Sys.getenv(pv$env)
  if (!nzchar(key)) stop(sprintf("No API key for %s. Enter it in the box or set the environment variable %s.", sub(" \\(.*", "", pv$label), pv$env))
  model <- if (is.null(model) || !nzchar(model)) pv$model else model
  if (is.null(post)) post <- function(b, k) .gt_llm_post(b, k, url = pv$url)
  extra <- if (grepl("gpt-oss", model)) pv$extra else pv$extra["max_completion_tokens"]
  body <- jsonlite::toJSON(c(list(model = model, messages = .gt_llm_prompt(facts, language), temperature = 0.2, stream = FALSE), extra), auto_unbox = TRUE)
  r <- post(as.character(body), key)
  js <- tryCatch(jsonlite::fromJSON(r$text, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(r$status) || is.na(r$status) || r$status >= 300 || is.null(js$choices)) {
    msg <- if (!is.null(js$error)) (if (is.list(js$error)) js$error$message else js$error) else substr(r$text, 1, 300)
    if (is.null(r$status) || is.na(r$status) || r$status == 0) stop(sprintf("Could not reach %s. Check the internet connection or a firewall/proxy. Details: %s", pv$url, msg))
    if (identical(as.integer(r$status), 429L)) stop(sprintf("%s rate limit reached (HTTP 429): %s Wait a minute, or try again tomorrow if the daily limit is used up.", sub(" \\(.*", "", pv$label), msg))
    stop(sprintf("%s request failed (HTTP %s): %s", sub(" \\(.*", "", pv$label), r$status, msg))
  }
  txt <- js$choices[[1]]$message$content
  if (is.null(txt) || !nzchar(trimws(txt))) stop("The model returned no text; try again or choose another model.")
  structure(txt, model = model)
}
gt_grok_interpret <- function(facts, key = Sys.getenv("XAI_API_KEY"), model = GROK_MODEL, language = "English", post = .gt_llm_post)
  as.character(gt_llm_interpret(facts, "grok", key, model, language, post = function(b, k) post(b, k)))

# Simple checks of wording that a model may get wrong (object of measurement, crossed vs nested).
gt_tidy_ai_text <- function(text) {   # typography only: no number or word is changed
  text <- gsub("([0-9]) %", "\\1%", text, perl = TRUE)
  text <- gsub("E \u03c1\u00b2", "E\u03c1\u00b2", text, fixed = TRUE)
  text <- gsub("\u2013(0\\.0+)\\b", "\\1", text, perl = TRUE)          # "-0.00" -> "0.00"
  text
}

gt_check_statements <- function(text, fac, md) {
  out <- character(0); obj <- fac$name[match(md$D, fac$letter)]
  lz <- regmatches(text, gregexpr("variance[^.;]{0,40}?(was|=|of)\\s*\\.[0-9]+", text, ignore.case = TRUE))[[1]]
  if (length(lz)) out <- c(out, sprintf("A variance is written without its leading zero (APA keeps it for values that can exceed 1): %s", paste(unique(lz), collapse = "; ")))
  named <- all(vapply(obj, function(o) grepl(sub("s$", "", o), text, ignore.case = TRUE), TRUE))
  if (!named || !grepl("object(s)? of measurement|differentiat|\u0e40\u0e1b\u0e49\u0e32\u0e2b\u0e21\u0e32\u0e22\u0e02\u0e2d\u0e07\u0e01\u0e32\u0e23\u0e27\u0e31\u0e14|\u0e2a\u0e34\u0e48\u0e07\u0e17\u0e35\u0e48\u0e27\u0e31\u0e14", text, ignore.case = TRUE))
    out <- c(out, sprintf("The text does not say what the object of measurement is (%s); readers may assume it is %s.", paste(obj, collapse = ", "), if (identical(md$D, fac$letter[1])) "something else" else fac$name[1]))
  if (any(lengths(fac$nest) > 0) && grepl("fully crossed|completely crossed", text, ignore.case = TRUE))
    out <- c(out, "The text calls the design fully crossed, but at least one facet is nested.")
  if (!identical(md$D, fac$letter[1]) && grepl(sprintf("object of measurement (was|were|is|are) (the )?%s", fac$name[1]), text, ignore.case = TRUE))
    out <- c(out, sprintf("The text names %s as the object of measurement; the object is %s.", fac$name[1], paste(obj, collapse = ", ")))
  out
}

# Numbers in `text` that cannot be matched to a number in `facts` (allowing the
# usual rounding and the APA leading-zero rule). Returns them as character.
gt_check_numbers <- function(text, facts) {
  num <- function(s) { x <- regmatches(s, gregexpr("(?<![A-Za-z0-9_])[-−]?\\d*\\.?\\d+", s, perl = TRUE))[[1]]
    suppressWarnings(as.numeric(gsub("−", "-", x))) }
  f <- num(facts); f <- f[!is.na(f)]; t <- unique(num(text)); t <- t[!is.na(t)]
  allowed <- c(f, round(f, 1), round(f, 2), round(f, 3), 95, 7, .80, .8, 80, 1, 2)
  bad <- t[!vapply(t, function(x) any(abs(abs(x) - abs(allowed)) < 5e-4 * pmax(1, abs(x))), TRUE)]
  format(bad, trim = TRUE)
}

# ---- optional: GTLab's own service on Cloudflare Workers AI ----------------------
GTLAB_AI_URL <- "https://gtlab-ai.stoupsychometrics.com/interpret"

.gt_http_post_json <- function(url, body_json, headers, timeout = 120) {   # headers: named character vector
  if (requireNamespace("curl", quietly = TRUE)) {
    h <- curl::new_handle(); curl::handle_setopt(h, postfields = body_json, timeout = timeout)
    do.call(curl::handle_setheaders, c(list(h), as.list(c("Content-Type" = "application/json", headers))))
    r <- curl::curl_fetch_memory(url, handle = h); return(list(status = r$status_code, text = rawToChar(r$content)))
  }
  if (!nzchar(Sys.which("curl"))) stop("Neither the R package 'curl' nor the curl program is available.")
  bf <- tempfile(); hf <- tempfile(); on.exit(unlink(c(bf, hf)), add = TRUE)
  writeLines(body_json, bf, useBytes = TRUE); writeLines(c("Content-Type: application/json", paste0(names(headers), ": ", headers)), hf); Sys.chmod(hf, "0600")
  out <- suppressWarnings(system2("curl", c("-sS", "-X", "POST", shQuote(url), "-H", shQuote(paste0("@", hf)),
                         "--data-binary", shQuote(paste0("@", bf)), "--max-time", timeout, "-w", shQuote("\n%{http_code}")), stdout = TRUE, stderr = TRUE))
  n <- length(out); list(status = suppressWarnings(as.integer(out[n])), text = paste(out[-n], collapse = "\n"))
}

gt_worker_interpret <- function(facts, key = Sys.getenv("GTLAB_AI_KEY"), url = Sys.getenv("GTLAB_AI_URL", GTLAB_AI_URL), language = "English",
                             post = function(b, k) .gt_http_post_json(url, b, c("X-GTLab-Key" = k))) {
  if (!nzchar(key)) stop("No access key for the GTLab server. Enter it in the box or set GTLAB_AI_KEY.")
  r <- post(as.character(jsonlite::toJSON(list(facts = facts, language = language), auto_unbox = TRUE)), key)
  js <- tryCatch(jsonlite::fromJSON(r$text, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(r$status) || is.na(r$status) || r$status == 0) stop(sprintf("Could not reach %s. Check the internet connection. Details: %s", url, substr(r$text, 1, 300)))
  if (r$status >= 300 || is.null(js$text)) stop(sprintf("GTLab server error (HTTP %s): %s", r$status, if (!is.null(js$error)) js$error else substr(r$text, 1, 300)))
  structure(js$text, model = js$model %||% "Workers AI")
}
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

# Deprecated names (before 0.4.0)
apa_results <- function(...) .gt_deprecated("apa_results", "gt_apa_results", ...)
apa_facts <- function(...) .gt_deprecated("apa_facts", "gt_apa_facts", ...)
llm_interpret <- function(...) .gt_deprecated("llm_interpret", "gt_llm_interpret", ...)
check_numbers <- function(...) .gt_deprecated("check_numbers", "gt_check_numbers", ...)
check_statements <- function(...) .gt_deprecated("check_statements", "gt_check_statements", ...)
worker_interpret <- function(...) .gt_deprecated("worker_interpret", "gt_worker_interpret", ...)
grok_interpret <- function(...) .gt_deprecated("grok_interpret", "gt_grok_interpret", ...)
tidy_ai_text <- function(...) .gt_deprecated("tidy_ai_text", "gt_tidy_ai_text", ...)
