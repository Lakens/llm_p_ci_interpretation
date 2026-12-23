# ─────────────────────────────────────────────────────────────────────────────
# Compares two module versions on the sentences Daniel Lakens coded, in the
# fresh set (development batches 4 to 10) and in the test set.
#
#   Rscript round2_score_versions.R <old version> <new version>
#   e.g. Rscript round2_score_versions.R ee0c3914 34c3d473   (5e and 5f)
#
# A version is the first 8 characters of the MD5 of the module file. Prints the
# scores and every coded sentence whose verdict changed. The rule changes
# written down in recode_fresh_set.csv and recode_20261222.csv are applied.
# ─────────────────────────────────────────────────────────────────────────────
args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 2) stop("Give two versions, e.g. ee0c3914 34c3d473", call. = FALSE)

read_all <- function(files) {
  do.call(rbind, lapply(files, function(f) {
    d <- read.csv(f, encoding = "UTF-8")
    d[, c("rowid", "sentence", "next_sentence", "stat_text", "misinterpreted",
          "misinterpretation_type", "abs_claim_form", "abs_out_of_scope", "explanation")]
  }))
}
read_codes <- function(path, recode_path) {
  codes <- read.csv(path, colClasses = "character", fileEncoding = "UTF-8-BOM")
  rc <- read.csv(recode_path, colClasses = "character")
  i <- match(rc$rowid, codes$rowid)
  codes$human_misinterpreted[i] <- rc$human_misinterpreted
  codes$human_category[i] <- rc$human_category
  codes[codes$human_misinterpreted %in% c("TRUE", "FALSE"), ]
}
score <- function(x, h) {
  found <- sum(x & h); fa <- sum(x & !h); miss <- sum(!x & h)
  sprintf("agrees %3d of %3d | false alarms %2d | misses %2d | flags right %3d of %3d | F1 %.3f",
          sum(x == h), length(h), fa, miss, found, found + fa, 2 * found / (2 * found + fa + miss))
}

sets <- list(
  fresh = list(codes = read_codes("validation_tool/codes/codes_fresh_daniel_lakens.csv",
                                  "validation_report/data/recode_fresh_set.csv"),
               files = function(v) list.files("round2/dev", sprintf("^(batch(0[4-9]|10)|coded_batch[0-9]+)_%s_gpt-oss-120b-capped\\.csv$", v), full.names = TRUE)),
  test = list(codes = read_codes("validation_tool/codes/codes_daniel_lakens.csv",
                                 "round2/rerun/recode_20261222.csv"),
              files = function(v) sprintf("round2/rerun/setAB_%s_gpt-oss-120b-capped.csv", v))
)
for (s in names(sets)) {
  codes <- sets[[s]]$codes
  runs <- lapply(args[1:2], function(v) read_all(sets[[s]]$files(v)))
  at <- lapply(runs, function(r) r[match(as.integer(codes$rowid), r$rowid), ])
  if (anyNA(at[[1]]$misinterpreted) || anyNA(at[[2]]$misinterpreted)) stop("Missing judgments in the ", s, " set")
  h <- codes$human_misinterpreted == "TRUE"
  old <- at[[1]]$misinterpreted; new <- at[[2]]$misinterpreted
  cat("\n====", s, "set:", length(h), "coded sentences,", sum(h), "misinterpretations\n")
  cat(args[1], score(old, h), "\n"); cat(args[2], score(new, h), "\n")
  cat("changed verdicts:", sum(old != new), " now right:", sum(old != h & new == h), " now wrong:", sum(old == h & new != h), "\n")
  for (i in which(old != new)) {
    cat(sprintf("\n[%s] %s | Daniel %s %s | old %s %s | new %s %s (out of scope %s)\n  STAT %s\n  S: %s\n  N: %s\n  WHY: %s\n",
      codes$rowid[i], if (new[i] == h[i]) "NOW RIGHT" else "NOW WRONG", h[i], codes$human_category[i],
      old[i], at[[1]]$abs_claim_form[i], new[i], at[[2]]$abs_claim_form[i], at[[2]]$abs_out_of_scope[i],
      substr(at[[2]]$stat_text[i], 1, 120), substr(at[[2]]$sentence[i], 1, 500),
      substr(at[[2]]$next_sentence[i], 1, 250), at[[2]]$explanation[i]))
  }
  # sentences without a human code (the test set has 300 of them): candidate false alarms
  common <- intersect(runs[[1]]$rowid, runs[[2]]$rowid)
  common <- setdiff(common, as.integer(codes$rowid))
  o <- runs[[1]][match(common, runs[[1]]$rowid), ]; n <- runs[[2]][match(common, runs[[2]]$rowid), ]
  cat("\nnot coded (or unsure):", length(common), "| flagged by", args[1], sum(o$misinterpreted), "| by", args[2], sum(n$misinterpreted), "\n")
  for (i in which(o$misinterpreted != n$misinterpreted)) {
    cat(sprintf("\n[%s] not coded | old %s | new %s %s\n  S: %s\n", n$rowid[i], o$misinterpreted[i],
      n$misinterpreted[i], n$abs_claim_form[i], substr(n$sentence[i], 1, 400)))
  }
}
