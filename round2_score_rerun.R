# ─────────────────────────────────────────────────────────────────────────────
# Scores a run of "judge test rows round2/rerun/setAB.csv" (round2_all_databases.R)
# against the human codes made with validation_tool/, and against version 4.
#
#   set A: the test sentences Daniel Lakens coded (validation_tool/codes/)
#   set B: 300 test sentences none of module v4, Claude or Fable flagged
#          (150 with a p value above .05, 150 others); not coded, so every
#          flag there is a candidate false alarm to check by hand
#
#   Rscript round2_score_rerun.R round2/rerun/setAB_<version>.csv
#
# Writes next to the run: <run>_errors.txt (set A sentences the run gets
# wrong, with the model's answers) and <run>_setB_flags.csv.
# ─────────────────────────────────────────────────────────────────────────────
args <- commandArgs(trailingOnly = TRUE)
run_path <- args[1]
codes_path <- "validation_tool/codes/codes_daniel_lakens.csv"

run <- read.csv(run_path, stringsAsFactors = FALSE, encoding = "UTF-8")
sets <- read.csv("round2/rerun/setAB.csv", stringsAsFactors = FALSE)
v4 <- read.csv("round2/round2_test_judged.csv", stringsAsFactors = FALSE, encoding = "UTF-8")
codes <- read.csv(codes_path, colClasses = "character", encoding = "UTF-8")
names(codes)[1] <- "rowid"
codes$rowid <- as.integer(codes$rowid)

d <- merge(sets, run[, c("rowid", "misinterpreted", "misinterpretation_type", "quoted_claim", "explanation",
                         intersect(c("abs_claim_form", "abs_reported_result", "abs_conclusion",
                                     "abs_out_of_scope", "def_misinterpreted", "def_type"), names(run)))],
           by = "rowid", all.x = TRUE)
names(d)[names(d) == "misinterpreted"] <- "new"
names(d)[names(d) == "misinterpretation_type"] <- "new_cat"
d <- merge(d, data.frame(rowid = v4$rowid, v4 = v4$misinterpreted, v4_cat = v4$misinterpretation_type,
                         sentence = v4$sentence, next_sentence = v4$next_sentence,
                         statistic = v4$stat_text), by = "rowid", all.x = TRUE)
# Rule changes decided by Daniel Lakens on 22 December 2026, written down in
# round2/rerun/recode_20261222.csv before any run of version 5 was scored:
# 'no X was found / observed' wording without 'significant' is the new
# category nonsig_not_found; a conclusion in the next sentence that needs the
# effect to be absent is nonsig_absence; 'evidence' wording is p_no_evidence.
# The code file itself is not changed. "original" as second argument scores
# against the codes as made.
recode_path <- "round2/rerun/recode_20261222.csv"
if (!"original" %in% args && file.exists(recode_path)) {
  rc <- read.csv(recode_path, colClasses = "character")
  i <- match(as.integer(rc$rowid), codes$rowid)
  codes$human_misinterpreted[i] <- rc$human_misinterpreted
  codes$human_category[i] <- rc$human_category
  message("Codes recoded for ", length(i), " sentences (", recode_path, ")")
} else message("Scored against the codes as made")
d <- merge(d, codes[, c("rowid", "verdict", "human_misinterpreted", "human_category", "human_notes")],
           by = "rowid", all.x = TRUE)
if (any(is.na(d$new))) message(sum(is.na(d$new)), " sentences have no judgment in this run")

cat("Run:", run_path, "  module version", unique(run$module_version), "\n\n")

# ---- set A ------------------------------------------------------------------
a <- d[d$set == "A" & d$human_misinterpreted %in% c("TRUE", "FALSE"), ]
h <- a$human_misinterpreted == "TRUE"
score <- function(x, h) {
  c(agree = sum(x == h), n = length(h), false_alarms = sum(x & !h), misses = sum(!x & h),
    found = sum(x & h), flags = sum(x))
}
cat("SET A (", nrow(a), "coded sentences, unsure left out; the human misinterpretations:", sum(h), ")\n")
for (p in c("all", "part1", "part2")) {
  s <- if (p == "all") rep(TRUE, nrow(a)) else a$part == p
  for (who in c("v4", "new")) {
    r <- score(a[[who]][s], h[s])
    cat(sprintf("  %-5s %-3s agrees on %3d of %3d | false alarms %2d | misses %2d | found %3d of %3d | %3d of %3d flags right\n",
                p, who, r["agree"], r["n"], r["false_alarms"], r["misses"], r["found"], sum(h[s]), r["found"], r["flags"]))
  }
}
both <- a$new & h
cat(sprintf("  category: new run matches the human category in %d of %d sentences both flagged (v4: %d of %d)\n",
            sum(a$new_cat[both] == a$human_category[both]), sum(both),
            sum(a$v4_cat[a$v4 & h] == a$human_category[a$v4 & h]), sum(a$v4 & h)))
cat(sprintf("  changed: %d sentences fixed, %d broken (relative to v4)\n",
            sum(a$v4 != h & a$new == h), sum(a$v4 == h & a$new != h)))

# ---- set B ------------------------------------------------------------------
b <- d[d$set == "B", ]
cat(sprintf("\nSET B (%d sentences none of v4, Claude or Fable flagged): new run flags %d (part 3: %d, part 4: %d); v4 flagged %d\n",
            nrow(b), sum(b$new), sum(b$new & b$part == "part3"), sum(b$new & b$part == "part4"), sum(b$v4)))

# ---- files for review -------------------------------------------------------
base <- tools::file_path_sans_ext(run_path)
wrong <- a[a$new != h, ]
con <- file(paste0(base, "_errors.txt"), "w", encoding = "UTF-8")
for (i in seq_len(nrow(wrong))) with(wrong[i, ], writeLines(sprintf(
  "[%d] %s | human %s %s | new %s %s | v4 %s | form %s | note %s\nSTAT: %s\nS: %s\nNEXT: %s\nREPORT: %s\nCONCLUSION: %s\nWHY: %s\n",
  rowid, if (new) "FALSE ALARM" else "MISS", human_misinterpreted, human_category, new, new_cat, v4,
  if (exists("abs_claim_form")) abs_claim_form else "", human_notes, statistic,
  substr(sentence, 1, 700), substr(next_sentence, 1, 300),
  if (exists("abs_reported_result")) abs_reported_result else "", if (exists("abs_conclusion")) abs_conclusion else "",
  explanation), con))
close(con)
write.csv(b[b$new, c("rowid", "part", "new_cat", "quoted_claim", "explanation", "statistic", "sentence", "next_sentence")],
          paste0(base, "_setB_flags.csv"), row.names = FALSE)
cat("\nWritten:", paste0(base, "_errors.txt"), "and", paste0(base, "_setB_flags.csv"), "\n")
