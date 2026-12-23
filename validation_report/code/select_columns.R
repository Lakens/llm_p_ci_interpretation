# Made the three files data/module_verdicts_*.csv, data/sentences_per_check.csv, data/claude_reference_development.csv
# and data/sampling_frame.csv from the full output of the module runs. The full output
# (with the model's reasoning, about 16 MB) is in the development repository,
# github.com/Lakens/llm_p_ci_interpretation. This script is included to show which
# columns were kept; it is not needed to render the report.
#
# Run from the main folder of that repository:
#   Rscript validation_report/code/select_columns.R

out <- "validation_report/data"
keep <- c("rowid", "misinterpreted", "misinterpretation_type")
read_run <- function(path, version, model, ...) {
  x <- read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")[, keep]
  cbind(version = version, model = model, ..., x)
}

# the prompt rounds of 22 December 2026, on sentences of the test set
rounds <- c("4" = "0371f2e5", "5" = "ce4513ec", "5c" = "8ae327f5", "5d" = "a7123d99", "5e" = "ee0c3914")
r <- do.call(rbind, lapply(names(rounds), function(v) read_run(
  sprintf("round2/rerun/setAB_%s_gpt-oss-120b-capped.csv", rounds[[v]]), v, "gpt-oss:120b")))
write.csv(r, file.path(out, "module_verdicts_prompt_rounds.csv"), row.names = FALSE, na = "")

# the check of nonsignificant p values in versions 5d to 5k (23 December 2026), on
# the coded sentences of both sets. nonsig_p: the sentence reports a p value that is
# not significant, so the check applies to it.
check <- c("5d" = "a7123d99", "5e" = "ee0c3914", "5f" = "34c3d473", "5g" = "38f55e61",
           "5h" = "8a674d68", "5i" = "9fe75ba9", "5j" = "7573f73b", "5k" = "5b926775")
coded <- list(
  fresh = read.csv("validation_report/data/codes/codes_fresh_daniel_lakens.csv", fileEncoding = "UTF-8-BOM")$rowid,
  test  = read.csv("validation_report/data/codes/codes_daniel_lakens.csv", fileEncoding = "UTF-8-BOM")$rowid)
n <- do.call(rbind, lapply(names(check), function(v) do.call(rbind, lapply(names(coded), function(set) {
  f <- if (set == "test") sprintf("round2/rerun/setAB_%s_gpt-oss-120b-capped.csv", check[[v]]) else
    list.files("round2/dev", sprintf("^(coded_)?batch(0[4-9]|10)_%s_gpt-oss-120b-capped\\.csv$", check[[v]]), full.names = TRUE)
  x <- do.call(rbind, lapply(f, function(p) read.csv(p, stringsAsFactors = FALSE, encoding = "UTF-8")[, c("rowid",
    "stat_text", "misinterpreted", "absence_checked", "abs_flag", "abs_claim_form", "abs_about_statistic", "abs_out_of_scope")]))
  x <- x[x$rowid %in% coded[[set]], ]
  stopifnot(setequal(x$rowid, coded[[set]]), !anyDuplicated(x$rowid))
  x$nonsig_p <- x$absence_checked & grepl("\\b[pP]('?s)?\\b|[pP][ -]?val|\\bn\\.?s\\.?\\b", x$stat_text, perl = TRUE)
  cbind(version = v, set = set, x[, c("rowid", "nonsig_p", "misinterpreted", "abs_flag", "abs_claim_form", "abs_about_statistic", "abs_out_of_scope")])
}))))
write.csv(n, file.path(out, "module_verdicts_nonsig_check.csv"), row.names = FALSE, na = "")

# how many sentences of the whole fresh set need the check of nonsignificant p values
e <- do.call(rbind, lapply(4:10, function(b) read.csv(sprintf("round2/dev/batch%02d_ee0c3914_gpt-oss-120b-capped.csv", b),
  stringsAsFactors = FALSE, encoding = "UTF-8")[, c("rowid", "stat_text", "absence_checked")]))
p <- grepl("\\b[pP]('?s)?\\b|[pP][ -]?val|\\bn\\.?s\\.?\\b", e$stat_text, perl = TRUE)
write.csv(data.frame(sentences = nrow(e), nonsig_check = sum(e$absence_checked & p)),
          file.path(out, "sentences_per_check.csv"), row.names = FALSE)

# version 4 on development batches 1 to 3 (15 November 2026)
d <- do.call(rbind, lapply(1:3, function(b) read_run(
  sprintf("round2/dev/batch%02d_58b06484.csv", b), "4", "gpt-oss:20b", batch = b)))
write.csv(d, file.path(out, "module_verdicts_development.csv"), row.names = FALSE, na = "")

# Claude's judgments of the same batches
k <- c("batch", "rowid", "final", "category", "either_ok")
ref <- rbind(read.csv("round2/dev/reference_batches01-02_rules20261115.csv")[, k],
             read.csv("round2/dev/reference_batch03_rules20261115.csv")[, k])
write.csv(ref, file.path(out, "claude_reference_development.csv"), row.names = FALSE, na = "")

# papers and sentences the samples were drawn from
f <- list.files("round2/parts/sentences", full.names = TRUE)
s <- do.call(rbind, lapply(f, function(p) {
  x <- readRDS(p)
  n <- table(x$table$paper_id)
  data.frame(database = sub("\\.rds$", "", basename(p)), papers = x$n_papers,
             papers_with_a_sentence = length(n), papers_with_two_or_more = sum(n >= 2), sentences = nrow(x$table))
}))
write.csv(s, file.path(out, "sampling_frame.csv"), row.names = FALSE)
