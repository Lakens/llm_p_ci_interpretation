# Reads the data files and calculates every number in report.qmd.
# Needs only the packages readxl and knitr.

read_text <- function(path) {
  read.csv(path, colClasses = "character", fileEncoding = "UTF-8-BOM", na.strings = "")
}
is_true <- function(x) toupper(as.character(x)) == "TRUE"

# agreement of TRUE/FALSE verdicts with TRUE/FALSE human codes
score <- function(verdict, human) {
  c(n = length(human), agree = sum(verdict == human), found = sum(verdict & human),
    false_alarms = sum(verdict & !human), misses = sum(!verdict & human))
}
# F1: the harmonic mean of precision and recall
f1 <- function(found, false_alarms, misses) 2 * found / (2 * found + false_alarms + misses)
# exact (Clopper-Pearson) 95% interval of a proportion
ci <- function(x, n) as.numeric(binom.test(x, n)$conf.int)
pct <- function(x, digits = 0) paste0(formatC(100 * x, format = "f", digits = digits), "%")
ci_text <- function(x, n, digits = 0) paste0(pct(ci(x, n)[1], digits), " to ", pct(ci(x, n)[2], digits))
num <- function(x) format(x, big.mark = ",", trim = TRUE)

# ---- round 1 ----------------------------------------------------------------
round1 <- as.data.frame(readxl::read_xlsx("data/p_ci_validation_stratified_435_labeled.xlsx"))
r1_ok <- !is.na(round1$model_misinterpreted)
r1_agree <- sum(is_true(round1$model_misinterpreted[r1_ok]) == is_true(round1$claude_misinterpreted[r1_ok]))

# ---- sampling ---------------------------------------------------------------
frame <- read.csv("data/sampling_frame.csv")

# ---- version 4 on the development batches -----------------------------------
dev <- merge(read.csv("data/module_verdicts_development.csv"),
             read.csv("data/claude_reference_development.csv"), by = c("batch", "rowid"))
dev$right <- dev$misinterpreted == dev$final | dev$either_ok   # either_ok: both answers were accepted beforehand
dev_table <- do.call(rbind, lapply(1:3, function(b) {
  x <- dev[dev$batch == b, ]
  data.frame(batch = b, n = nrow(x), right = sum(x$right),
             false_alarms = sum(!x$right & x$misinterpreted), misses = sum(!x$right & !x$misinterpreted))
}))

# ---- test set: version 4, two Claude reviews, human codes -------------------
test <- as.data.frame(readxl::read_xlsx("data/round2_test_for_coding.xlsx", sheet = "to_code", guess_max = 5000))
test$rowid <- as.character(test$rowid)
for (v in c("model", "claude", "fable")) test[[v]] <- is_true(test[[paste0(v, "_misinterpreted")]])
test_claude <- score(test$model, test$claude)
test_reviews_agree <- sum(test$claude == test$fable)

codes_test <- read_text("data/codes/codes_daniel_lakens.csv")
stopifnot(!anyDuplicated(codes_test$rowid), all(codes_test$rowid %in% test$rowid))
i <- match(codes_test$rowid, test$rowid)
stopifnot(is_true(codes_test$model_misinterpreted) == test$model[i])   # codes and workbook belong together
codes_test[c("model", "claude", "fable")] <- test[i, c("model", "claude", "fable")]
decided_test <- codes_test[!is.na(codes_test$human_misinterpreted), ]
p1 <- decided_test[decided_test$part == "part1", ]
test_part1 <- sapply(c(model = "model", claude = "claude", fable = "fable"),
                     function(v) sum(p1[[v]] == is_true(p1$human_misinterpreted)))

# ---- prompt rounds on the coded test sentences ------------------------------
recode <- function(codes, path) {
  r <- read_text(path)
  k <- match(r$rowid, codes$rowid)
  stopifnot(!anyNA(k))
  codes$human_misinterpreted[k] <- r$human_misinterpreted
  codes$human_category[k] <- r$human_category
  codes
}
codes_rounds <- recode(codes_test, "data/recode_test_set.csv")
codes_rounds <- codes_rounds[!is.na(codes_rounds$human_misinterpreted), ]
sets <- read.csv("data/prompt_round_sentences.csv", colClasses = "character")
runs <- read.csv("data/module_verdicts_prompt_rounds.csv", colClasses = "character")
set_b <- sets$rowid[sets$set == "B"]
human_rounds <- is_true(codes_rounds$human_misinterpreted)
round_row <- function(version, model, rowid, verdict) {
  v <- verdict[match(codes_rounds$rowid, rowid)]
  stopifnot(!anyNA(v))
  data.frame(version = version, model = model, t(score(v, human_rounds)), set_b = sum(verdict[match(set_b, rowid)]))
}
rounds <- rbind(
  round_row("4", "gpt-oss:20b", test$rowid, test$model),
  do.call(rbind, lapply(c("4", "5", "5c", "5d", "5e"), function(v) {
    x <- runs[runs$version == v, ]
    round_row(v, "gpt-oss:120b", x$rowid, is_true(x$misinterpreted))
  })))

# errors of 5d that 5e no longer makes, and new errors of 5e
right_on <- function(v) {
  x <- runs[runs$version == v, ]
  is_true(x$misinterpreted)[match(codes_rounds$rowid, x$rowid)] == human_rounds
}
changed_5e <- c(fixed = sum(!right_on("5d") & right_on("5e")), new = sum(right_on("5d") & !right_on("5e")))

# ---- fresh set --------------------------------------------------------------
fresh <- as.data.frame(readxl::read_xlsx("data/round2_fresh_for_coding.xlsx", sheet = "to_code", guess_max = 5000))
fresh$rowid <- as.character(fresh$rowid)
stopifnot(length(intersect(fresh$paper_id, test$paper_id)) == 0)
shown <- is_true(fresh$model_misinterpreted)
other <- is_true(fresh$other_misinterpreted)
fresh$v5d <- ifelse(fresh$shown_version == "5d", shown, other)
fresh$v5e <- ifelse(fresh$shown_version == "5e", shown, other)
fresh$claude <- is_true(fresh$claude_misinterpreted)
fresh$shown <- shown

# the same four parts as the coding tool (validation_tool/validation_logic.js)
has_p_above_05 <- function(statistic) {
  vapply(strsplit(statistic, ";\\s*"), function(s) {
    labelled <- grepl("[nonsignificant]", s, fixed = TRUE)
    significant <- grepl("[significant]", s, fixed = TRUE)
    m <- regmatches(s, regexec("\\bp(?:[\\s-]*values?)?\\s*(=|>|\u2265|>=)\\s*(\\d*\\.?\\d+)", s,
                               perl = TRUE, ignore.case = TRUE))
    value <- vapply(m, function(z) if (length(z)) as.numeric(z[3]) else NA_real_, 0)
    any(labelled | (!significant & !is.na(value) & value > .05 & value <= 1))
  }, logical(1))
}
all_flag <- fresh$v5d & fresh$v5e & fresh$claude
no_flag <- !fresh$v5d & !fresh$v5e & !fresh$claude
fresh$part <- ifelse(all_flag, "part2", ifelse(!no_flag, "part1",
                     ifelse(has_p_above_05(fresh$statistic), "part3", "part4")))
part_n <- table(factor(fresh$part, paste0("part", 1:4)))

codes_raw <- read_text("data/codes/codes_fresh_daniel_lakens.csv")
stopifnot(!anyDuplicated(codes_raw$rowid), all(codes_raw$rowid %in% fresh$rowid))
i <- match(codes_raw$rowid, fresh$rowid)
stopifnot(is_true(codes_raw$model_misinterpreted) == fresh$shown[i], codes_raw$part == fresh$part[i])
codes <- recode(codes_raw, "data/recode_fresh_set.csv")
add <- c("v5d", "v5e", "claude", "shown", "shown_version", "statistic", "sentence", "next_sentence", "claude_certainty")
codes[add] <- fresh[i, add]
codes$first_verdict_changed <- codes$verdict != codes$first_verdict
unsure <- codes[is.na(codes$human_misinterpreted), ]
done <- codes[!is.na(codes$human_misinterpreted), ]
done$human <- is_true(done$human_misinterpreted)
done_raw <- codes_raw[match(done$rowid, codes_raw$rowid), ]

part_scores <- function(who, d = done, human = d$human) {
  t(sapply(paste0("part", 1:4), function(p) score(d[[who]][d$part == p], human[d$part == p])))
}
judges <- c("Version 5d" = "v5d", "Version 5e" = "v5e", "Claude" = "claude")
flags <- t(sapply(judges, function(v) {
  x <- done[done[[v]], ]
  c(flagged = sum(fresh[[v]]), coded = nrow(x), right = sum(x$human))
}))
overall <- sapply(judges, function(v) score(done[[v]], done$human))
raw_scores <- sapply(judges, function(v) score(done[[v]], is_true(done_raw$human_misinterpreted)))

# sentences nobody flagged: coded so far, misinterpretations found
unflagged <- lapply(c(part3 = "part3", part4 = "part4"), function(p) {
  x <- done[done$part == p, ]
  list(total = part_n[[p]], coded = nrow(x), found = sum(x$human))
})
# share of the misinterpretations found by 5e, if the sentences not flagged by
# anyone hold 'extra' more misinterpretations
found_5e <- overall["found", "Version 5e"]
missed_flagged <- score(done$v5e[done$part %in% c("part1", "part2")],
                        done$human[done$part %in% c("part1", "part2")])[["misses"]]
sensitivity <- function(extra) found_5e / (found_5e + missed_flagged + extra)

# sentences on which 5d and 5e differ: which is right, and does the coder side
# with the version that was shown?
differ <- done[done$v5d != done$v5e, ]
right_5e <- sum(differ$v5e == differ$human)
sided_with_shown <- sum(differ$shown == differ$human)

errors_5e <- merge(done[done$v5e != done$human, ], read_text("data/error_types_5e.csv"), by = "rowid", all.x = TRUE)
errors_5e$error <- ifelse(errors_5e$human, "miss", "false alarm")
errors_5e$type[is.na(errors_5e$type)] <- "Not yet classified"

# ---- sentences with a p value above .05 -------------------------------------
# Every such sentence that nobody flagged is in part 3. When part 3 is coded
# completely, the share of misinterpretations found is known for these sentences.
done$nonsig <- has_p_above_05(done$statistic)
nonsig_total <- sum(has_p_above_05(fresh$statistic))
nonsig_scores <- sapply(judges, function(v) score(done[[v]][done$nonsig], done$human[done$nonsig]))
other_scores  <- sapply(judges, function(v) score(done[[v]][!done$nonsig], done$human[!done$nonsig]))

# part 3 sentences whose code may not follow the rules (read by Claude after the coding)
questions <- merge(read_text("data/part3_questions.csv"), done[c("rowid", "part", "human", "sentence")], by = "rowid")
stopifnot(nrow(questions) == nrow(read_text("data/part3_questions.csv")), questions$part == "part3")
questions <- questions[!questions$human, ]   # leaves out sentences recoded since
