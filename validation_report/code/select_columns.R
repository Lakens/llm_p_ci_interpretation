# Made the two files data/module_verdicts_*.csv, data/claude_reference_development.csv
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
