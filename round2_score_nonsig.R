# ─────────────────────────────────────────────────────────────────────────────
# Scores the check of nonsignificant p values on its own (the single default
# check of version 5h and later), for one or more module versions.
#
#   Rscript round2_score_nonsig.R <version> [<version> ...] [errors]
#
# A version is the first 8 characters of the MD5 of the module file. Uses the
# sentences Daniel Lakens coded that report a p value that is not significant.
# Sentences he coded as another kind of misinterpretation (what a p value or a
# confidence interval means) are left out: they belong to the optional checks.
# "errors" also prints the verdicts that differ between the first and last run.
# ─────────────────────────────────────────────────────────────────────────────
args <- commandArgs(trailingOnly = TRUE)
show <- "errors" %in% args
versions <- setdiff(args, "errors")
if (!length(versions)) stop("Give at least one version, e.g. 34c3d473", call. = FALSE)
nonsig_categories <- c("nonsig_absence", "nonsig_not_found", "p_no_evidence")

codes <- function(set) {
  p <- if (set == "fresh") c("validation_tool/codes/codes_fresh_daniel_lakens.csv", "validation_report/data/recode_fresh_set.csv") else
    c("validation_tool/codes/codes_daniel_lakens.csv", "round2/rerun/recode_20261222.csv")
  a <- read.csv(p[1], colClasses = "character", fileEncoding = "UTF-8-BOM")
  rc <- read.csv(p[2], colClasses = "character")
  i <- match(rc$rowid, a$rowid)
  a$human_misinterpreted[i] <- rc$human_misinterpreted
  a$human_category[i] <- rc$human_category
  a[a$human_misinterpreted %in% c("TRUE", "FALSE"), ]
}
run <- function(set, v) {
  f <- if (set == "fresh") list.files("round2/dev", sprintf("^(coded_)?batch(0[4-9]|10)_%s_gpt-oss-120b-capped\\.csv$", v), full.names = TRUE) else
    sprintf("round2/rerun/setAB_%s_gpt-oss-120b-capped.csv", v)
  d <- do.call(rbind, lapply(f, function(x) read.csv(x, encoding = "UTF-8")[, c("rowid", "sentence", "next_sentence", "stat_text", "abs_flag", "abs_claim_form", "abs_explanation", "absence_checked")]))
  d$in_scope <- d$absence_checked & grepl("\\b[pP]('?s)?\\b|[pP][ -]?val|\\bn\\.?s\\.?\\b", d$stat_text, perl = TRUE)
  d
}
line <- function(x, h) {
  f <- sum(x & h); a <- sum(x & !h); m <- sum(!x & h)
  sprintf("right %3d of %3d | false alarms %2d | misses %2d | recall %.1f%% | precision %.1f%% | F1 %.3f",
          sum(x == h), length(h), a, m, 100 * f / (f + m), 100 * f / (f + a), 2 * f / (2 * f + a + m))
}
total <- list()
for (set in c("fresh", "test")) {
  a <- codes(set)
  runs <- lapply(versions, run, set = set)
  first <- runs[[1]][match(a$rowid, runs[[1]]$rowid), ]
  keep <- first$in_scope %in% TRUE & (a$human_misinterpreted == "FALSE" | a$human_category %in% nonsig_categories)
  a <- a[keep, ]
  h <- a$human_misinterpreted == "TRUE"
  at <- lapply(runs, function(r) r[match(a$rowid, r$rowid), ])
  cat("\n====", set, "set:", length(h), "sentences with a nonsignificant p value,", sum(h), "misinterpretations\n")
  for (i in seq_along(versions)) {
    x <- at[[i]]$abs_flag
    if (anyNA(x)) stop(versions[i], " has missing judgments in the ", set, " set")
    cat(versions[i], line(x, h), "\n")
    total[[versions[i]]] <- rbind(total[[versions[i]]], data.frame(x = x, h = h, set = set))
  }
  other <- setdiff(runs[[1]]$rowid[runs[[1]]$in_scope], codes(set)$rowid)
  if (set == "test") for (i in seq_along(versions)) {
    cat(versions[i], "flags", sum(runs[[i]]$abs_flag[match(other, runs[[i]]$rowid)]), "of", length(other), "sentences that were not coded\n")
  }
  if (show && length(versions) > 1) {
    o <- at[[1]]; n <- at[[length(at)]]
    for (k in which(o$abs_flag != n$abs_flag)) {
      cat(sprintf("\n[%s] %s | Daniel %s %s | %s -> %s\n S: %s\n N: %s\n WHY: %s\n", a$rowid[k], if (n$abs_flag[k] == h[k]) "NOW RIGHT" else "NOW WRONG",
                  h[k], a$human_category[k], o$abs_claim_form[k], n$abs_claim_form[k], substr(n$sentence[k], 1, 330), substr(n$next_sentence[k], 1, 150), n$abs_explanation[k]))
    }
  }
}
cat("\n==== both sets together\n")
for (v in versions) cat(v, line(total[[v]]$x, total[[v]]$h), "\n")
if (length(versions) > 1) for (v in versions[-1]) {
  o <- total[[versions[1]]]; n <- total[[v]]
  b <- sum(o$x != o$h & n$x == n$h); w <- sum(o$x == o$h & n$x != n$h)
  cat(sprintf("%s compared with %s: %d better, %d worse, sign test p = %.3f\n", v, versions[1], b, w, if (b + w) binom.test(b, b + w)$p.value else 1))
}
