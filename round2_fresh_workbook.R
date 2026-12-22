# Builds round2/round2_fresh_for_coding.xlsx: the fresh sentences (development
# batches 4 to 10, not used to write any prompt) for manual coding in
# validation_tool/. Needs, for every batch, the results of the two module
# versions (round2_all_databases.R, step "judge dev <batch>") and the blind
# Claude review (round2/dev/reference_batches04-10_rules20261222.csv).
#
# One of the two versions, chosen at random per sentence, is the verdict the
# coder sees first (shown_version); the other is revealed afterwards. So the
# coding does not favour either version.
#
# Usage: Rscript round2_fresh_workbook.R [<folder with results> <output file>]

args <- commandArgs(trailingOnly = TRUE)
dev_dir  <- if (length(args) >= 1) args[1] else "round2/dev"
out_xlsx <- if (length(args) >= 2) args[2] else "round2/round2_fresh_for_coding.xlsx"
versions <- c("5d" = "a7123d99", "5e" = "ee0c3914")
batches  <- 4:10
SEED     <- 20261222

# the module's own functions (labels of p values, categories)
mod <- new.env()
sys.source("stat_p_ci_interpretation_v5e.R", mod)

dev <- read.csv("round2/round2_dev.csv", stringsAsFactors = FALSE)
split_tab <- read.csv("round2/round2_dev_sentences.csv", stringsAsFactors = FALSE, na.strings = character(0))
d <- merge(dev[dev$batch %in% batches, ], split_tab, by = "rowid")
d <- d[order(d$rowid), ]

# results of one version, in the order of d
read_version <- function(v) {
  f <- file.path(dev_dir, sprintf("batch%02d_%s_gpt-oss-120b-capped.csv", batches, v))
  cols <- c("rowid", "misinterpreted", "misinterpretation_type", "quoted_claim", "explanation", "feedback")
  x <- do.call(rbind, lapply(f, function(p) read.csv(p, stringsAsFactors = FALSE, encoding = "UTF-8")[, cols]))
  x <- x[match(d$rowid, x$rowid), ]
  stopifnot(!anyNA(x$rowid), !anyNA(x$misinterpreted))
  x$misinterpretation_type[!x$misinterpreted] <- NA
  x
}
res <- lapply(versions, read_version)

ref <- read.csv(file.path(dev_dir, "reference_batches04-10_rules20261222.csv"),
                stringsAsFactors = FALSE, encoding = "UTF-8")
ref <- ref[match(d$rowid, ref$rowid), ]
stopifnot(!anyNA(ref$rowid), !anyNA(ref$misinterpreted))

set.seed(SEED)
first <- sample(rep(1:2, length.out = nrow(d)))   # which version is shown
pick <- function(col, which) ifelse(which == 1, res[[1]][[col]], res[[2]][[col]])

sheet <- data.frame(
  rowid = d$rowid, batch = d$batch, database = d$database, paper_id = d$paper_id, stratum = d$stratum,
  statistic = mod$.p_ci_label_stat(d$stat_text), sentence = d$sentence, next_sentence = d$next_sentence,
  shown_version = names(versions)[first],
  model_misinterpreted = pick("misinterpreted", first), model_category = pick("misinterpretation_type", first),
  model_quoted_claim = pick("quoted_claim", first), model_explanation = pick("explanation", first),
  model_feedback = pick("feedback", first),
  other_version = names(versions)[3 - first],
  other_misinterpreted = pick("misinterpreted", 3 - first), other_category = pick("misinterpretation_type", 3 - first),
  other_why = pick("explanation", 3 - first),
  claude_misinterpreted = ref$misinterpreted, claude_category = ref$category,
  claude_certainty = ref$certainty, claude_quoted_claim = ref$quoted_claim, claude_why = ref$why,
  human_misinterpreted = NA, human_category = NA, human_notes = NA,
  stringsAsFactors = FALSE
)
differs <- sheet$model_misinterpreted != sheet$claude_misinterpreted |
  sheet$model_misinterpreted != sheet$other_misinterpreted
priority <- ifelse(differs, 1, ifelse(sheet$model_misinterpreted, 2, 3))
sheet <- sheet[order(priority, sheet$database, sheet$rowid), ]
sheet <- cbind(coding_order = seq_len(nrow(sheet)), sheet)

cats <- union(names(mod$.p_ci_categories()), "nonsig_not_found")
wb <- openxlsx::createWorkbook()
openxlsx::addWorksheet(wb, "to_code")
openxlsx::writeData(wb, "to_code", sheet)
openxlsx::freezePane(wb, "to_code", firstRow = TRUE)
openxlsx::addWorksheet(wb, "lists")
openxlsx::writeData(wb, "lists", data.frame(value = c("TRUE", "FALSE")), startCol = 1)
openxlsx::writeData(wb, "lists", data.frame(category = cats), startCol = 2)
openxlsx::addWorksheet(wb, "review_rules")
openxlsx::writeData(wb, "review_rules", data.frame(
  rules = readLines("round2/review_instructions_20261222.md", warn = FALSE, encoding = "UTF-8")))
openxlsx::saveWorkbook(wb, out_xlsx, overwrite = TRUE)

message(sprintf("Saved %s: %d sentences; %d with a disagreement, %d flagged by all, %d flagged by none",
                out_xlsx, nrow(sheet), sum(priority == 1), sum(priority == 2), sum(priority == 3)))
for (i in 1:2) message(sprintf("Version %s: %d flagged; same verdict as Claude on %d; %d flagged only by the module, %d only by Claude",
  names(versions)[i], sum(res[[i]]$misinterpreted), sum(res[[i]]$misinterpreted == ref$misinterpreted),
  sum(res[[i]]$misinterpreted & !ref$misinterpreted), sum(!res[[i]]$misinterpreted & ref$misinterpreted)))
message(sprintf("Claude: %d flagged (%d borderline). The two versions differ on %d sentences",
                sum(ref$misinterpreted), sum(ref$certainty == "borderline"), sum(res[[1]]$misinterpreted != res[[2]]$misinterpreted)))
