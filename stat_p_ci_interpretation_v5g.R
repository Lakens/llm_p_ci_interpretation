#' P-Value and Confidence Interval Interpretation Check
#'
#' @description
#' Uses a large language model (LLM) to check whether sentences that interpret a reported *p* value or confidence interval define or use that statistic correctly. Covers two distinct kinds of misinterpretation: (1) specific, well-documented technical errors in what a *p* value or confidence interval means.
#'
#' @details
#' The module first uses [extract_p_values()] and a confidence-interval pattern to find every sentence that reports a *p* value or a confidence interval, then expands each match to its full sentence plus the next one. When `llm_use()` is enabled, the LLM checks each sentence in two separate calls: one for absence claims (a nonsignificant result read as showing that an effect is absent or that groups are the same; skipped when every *p* value of interest is significant), and one for what the *p* value or confidence interval means (the other categories below). Whether each *p* value is significant at .05 is decided by the code and given to the LLM.
#'
#' - **ci_prob_of_parameter**: treating the confidence level as the probability that the true (fixed) population parameter lies within the interval.
#' - **ci_confidence_in_realized_interval**: treating the confidence level as applying to this one already-computed interval, rather than to the procedure that generated it.
#' - **ci_property_of_sample**: treating the confidence interval as describing a property of the sample itself (e.g. its variability), rather than an estimate of a population parameter.
#' - **ci_vague**: describing a confidence interval in a way that is vague or incomplete rather than technically wrong (e.g. omitting the "repeated sampling" procedure the confidence level actually refers to).
#' - **p_null_true**: treating the *p* value as the probability that the null hypothesis is true (including the complementary phrasing "1 - p is the probability the alternative hypothesis is correct", the same claim from the other side).
#' - **p_due_to_chance**: treating the *p* value as the probability that the observed result occurred "by chance" or is a "coincidence".
#' - **p_data_given_null_incomplete**: defining the *p* value as the probability of the observed data given the null hypothesis, omitting that it is the probability of the observed data *or more extreme* data.
#' - **p_alpha_error_of_result**: treating alpha (or the *p* value) as the probability that this specific significant finding is itself wrong or a false positive, rather than the long-run Type I error rate of the testing procedure.
#' - **nonsig_absence**: treating a nonsignificant *p* value (or a confidence interval that includes the null value) as showing that the effect is absent or effectively zero, or that groups or conditions are the same (e.g. "the groups did not differ", "scores were similar"). This includes claims that a model fits or that an assumption holds (e.g. "the variances were equal"), and claims that there is no large or meaningful difference.
#' - **p_no_evidence**: treating a nonsignificant *p* value as showing that the data provide no evidence or no support for a hypothesis (e.g. "there was no evidence for an effect", "the hypothesis was not supported"); see Lakens (2022).
#' - **p_other**: another incorrect statement of what the *p* value itself is or means, not covered above.
#'
#' This module does not evaluate whether the underlying statistical test itself was appropriate, whether a reported number is correct, or whether a SIGNIFICANT result's importance/effect size is overclaimed — only whether the sentence's own definition or use of what the *p* value or confidence interval means is technically correct, including whether nonsignificance is incorrectly read as proof of no effect.
#'
#' Without an LLM (`llm_use(FALSE)`), the module only lists the sentences that contain a *p* value or confidence interval, without judging their interpretation, since there is no reliable regex-only way to detect a misinterpretation.
#'
#' If you want to help improve the module, reach out to the Metacheck development team.
#'
#' @keywords results
#'
#' @author Daniel Lakens (\email{D.Lakens@tue.nl})
#'
#' @references
#' Morey, R. D., Hoekstra, R., Rouder, J. N., Lee, M. D., & Wagenmakers, E.-J. (2016). The fallacy of placing confidence in confidence intervals. Psychonomic Bulletin & Review, 23(1), 103–123. https://doi.org/10.3758/s13423-015-0947-8
#'
#' Murphy, S. L., Merz, R., Reimann, L.-E., & Fernández, A. (2025). Nonsignificance misinterpreted as an effect's absence in psychology: Prevalence and temporal analyses. Royal Society Open Science, 12(3), 242167. https://doi.org/10.1098/rsos.242167
#'
#' Greenland, S., Senn, S. J., Rothman, K. J., Carlin, J. B., Poole, C., Goodman, S. N., & Altman, D. G. (2016). Statistical tests, P values, confidence intervals, and power: A guide to misinterpretations. European Journal of Epidemiology, 31(4), 337–350. https://doi.org/10.1007/s10654-016-0149-3
#'
#' @import dplyr
#'
#' @param paper a paper object or paperlist object
#' @param seed a seed for the LLM
#'
#' @returns a list
stat_p_ci_interpretation <- function(paper, seed = 8675309) {
  # find p-value and CI sentences ----
  p <- extract_p_values(paper)
  p$stat_type <- "p_value"
  p$stat_text <- p$text

  # A bare bracketed pair only counts as an interval when at least one of its
  # numbers has a decimal point: "[0.12, 0.98]" matches, "[50, 51]" does not.
  # Numbered reference citations ("as shown before [50, 51]") are whole-number
  # pairs; in journals that cite this way (BMC, PLOS, Nature) they were about
  # half of all matches. A whole-number interval is still found when it is
  # labelled, through the first two alternatives ("95% CI [2, 5]").
  ci_pattern <- paste0(
    "\\b\\d{1,3}\\s*%\\s*(CI|confidence interval)", # "95% CI" / "95% confidence interval"
    "|CI\\s*(_?\\d{1,3})?\\s*[:=]?\\s*\\[\\s*-?\\d", # "CI = [...]" / "CI_95 [..."
    "|\\[\\s*-?\\d+\\.\\d+\\s*,\\s*-?\\d+(\\.\\d+)?\\s*\\]", # "[0.12, 0.98]" / "[0.5, 2]"
    "|\\[\\s*-?\\d+\\s*,\\s*-?\\d+\\.\\d+\\s*\\]" # "[2, 3.5]"
  )
  ci <- text_search(paper, ci_pattern, return = "match", perl = TRUE)
  ci$stat_type <- "confidence_interval"
  ci$stat_text <- ci$text

  # Combine on shared columns only (extract_p_values() adds p_comp/p_value
  # that a CI match never has, and vice versa is not applicable here since CI
  # matches carry no extra columns) -- dplyr::bind_rows() fills the p-only
  # columns with NA for CI rows automatically.
  stats_found <- dplyr::bind_rows(p, ci)

  # Expand each match to its sentence PLUS the one immediately following it.
  # The interpretation of a statistic is very often not in the same sentence
  # that reports it at all -- "t(45) = 1.2, p = .24. This suggests the
  # intervention has no measurable impact." -- so a plus = 0 (same-sentence-
  # only) window misses the actual interpretive claim entirely; plus = 1
  # catches the common "statistic sentence, then interpretive sentence right
  # after" pattern without pulling in a whole paragraph's unrelated content.
  stats_found <- expand_text(stats_found, paper, expand_to = c("sentence"), plus = 1)

  # A single ORIGINAL sentence reporting several statistics (common: "t(28) =
  # 2.40, p = .02, 95% CI [0.10, 0.90]") produces one row per match here, all
  # sharing the same text_id (the match's own un-expanded sentence position) --
  # grouping on text_id, not on `expanded`, is required now that the window
  # extends past the matched sentence: two DIFFERENT original sentences can
  # otherwise land on overlapping/adjacent expanded windows and would be
  # wrongly merged by grouping on `expanded` text alone. Every matched
  # statistic in the group is combined into ONE stat_text (so the report shows
  # everything the judgment actually covers, not just the first match), and
  # the group is judged/reported once via its (first, arbitrary but
  # consistent) row's `expanded` window.
  stats_found <- stats_found |>
    dplyr::mutate(
      stat_text = paste(unique(stat_text), collapse = "; "),
      .by = dplyr::any_of(c("paper_id", "section_id", "paragraph_id", "text_id"))
    )
  stats_found <- stats_found[!duplicated(stats_found[c("paper_id", "section_id",
                                                        "paragraph_id", "text_id")]), ,
                            drop = FALSE]

  # The sentence that reports the statistic on its own, and the rest of the
  # window as the next sentence: the judging step marks the two apart.
  if (nrow(stats_found) > 0) {
    keys <- c("paper_id", "section_id", "paragraph_id", "text_id")
    one <- expand_text(stats_found[, keys], paper, expand_to = "sentence", plus = 0)
    one <- one[!duplicated(one[keys]), c(keys, "expanded")]
    names(one)[names(one) == "expanded"] <- "sentence"
    stats_found <- dplyr::left_join(stats_found, one, by = keys)
    starts <- !is.na(stats_found$sentence) & startsWith(stats_found$expanded, stats_found$sentence)
    stats_found$sentence[!starts] <- stats_found$expanded[!starts]
    stats_found$next_sentence <- ifelse(starts,
      trimws(substring(stats_found$expanded, nchar(stats_found$sentence) + 1)), "")
  } else {
    stats_found$sentence <- character(0)
    stats_found$next_sentence <- character(0)
  }

  llm_failed <- FALSE
  # Upfront check against the CURRENT llm_max_calls() cap: one distinct
  # sentence needs one LLM call (llm() calls once per unique `expanded`
  # value, and stats_found is already deduplicated to one row per matched
  # sentence -- see the grouping above), so nrow(stats_found) is the exact
  # call count this run needs, never an underestimate. A statistics-heavy
  # paper can easily need more than the package default of 30 -- surface a
  # clear, specific message (with the exact command to raise it) here,
  # before llm()'s own generic error aborts the module run without any
  # paper-specific context (which module, which paper, how many sentences).
  # Version 2: the definition check asks once per sentence, and the absence
  # check once more for each sentence whose statistic is not all significant.
  # (llm_max_calls() applies to each llm() call; this is the larger of the two.)
  n_needed <- nrow(stats_found)
  n_cap <- llm_max_calls()
  if (n_needed > n_cap && llm_use()) {
    stop(sprintf(
      paste0("stat_p_ci_interpretation needs %d LLM call%s for this paper's ",
             "%d p-value/CI sentence%s, but llm_max_calls() is set to %d. ",
             "Run llm_max_calls(%d) (or higher) before this module to allow it."),
      n_needed, plural(n_needed), n_needed, plural(n_needed), n_cap, n_needed
    ), call. = FALSE)
  }

  if (nrow(stats_found) > 0 && llm_use()) {
    ## LLM interpretation check ----
    judged <- .p_ci_llm_judge(stats_found, seed)
    llm_model_used <- judged$model
    table <- judged$table
    llm_failed <- isTRUE(judged$failed)

    report_text <- sprintf(
      "We used the LLM model '%s' to check whether %d sentence%s interpreting a reported *p* value or confidence interval did so correctly.",
      llm_model_used, nrow(stats_found), plural(nrow(stats_found))
    )
    if (!judged$structured) {
      report_text <- c(report_text,
        "(The provider does not support structured outputs for this schema; used prompt-based extraction instead.)")
    }
    # Where the check errs (validation round 2: version 4 judged 1,045 of
    # 1,080 sentences from 18 paper databases right; wording approved by
    # Daniel Lakens, 15 November 2026).
    report_text <- c(report_text, paste(
      "This check uses a language model and is not perfect. In our validation (1,080 sentences from",
      "18 journals, judged against the module's rules), it judged about 97% of sentences correctly.",
      "It is most likely to miss an absence claim that is phrased indirectly ('returned to baseline',",
      "'remained steady'), that appears in the sentence after the statistic, or that follows correct",
      "wording ('did not differ significantly, so the groups were equal'). It can wrongly flag",
      "results supported by a Bayes factor, and 'but not for' after a significant effect. Check flagged sentences, and read sentences that",
      "report nonsignificant results yourself."
    ))
  } else if (nrow(stats_found) > 0) {
    ## no LLM: list only ----
    table <- stats_found
    table$misinterpreted <- NA
    table$misinterpretation_type <- NA_character_
    table$explanation <- NA_character_
    report_text <- "You chose to not use an LLM to assess whether these interpretations are correct, so please check each sentence below manually."
  } else {
    table <- stats_found
    table$misinterpreted <- logical(0)
    table$misinterpretation_type <- character(0)
    table$explanation <- character(0)
  }

  # guidance ----
  greenland2016 <- bibentry(
    bibtype = "Article",
    title = "Statistical tests, P values, confidence intervals, and power: A guide to misinterpretations",
    author = c(
      person("Sander", "Greenland"),
      person("Stephen J.", "Senn"),
      person("Kenneth J.", "Rothman"),
      person("John B.", "Carlin"),
      person("Charles", "Poole"),
      person("Steven N.", "Goodman"),
      person("Douglas G.", "Altman")
    ),
    journal = "European Journal of Epidemiology",
    year = 2016,
    volume = 31,
    number = 4,
    pages = "337--350",
    doi = "10.1007/s10654-016-0149-3"
  )

  morey2016 <- bibentry(
    bibtype = "Article",
    title = "The fallacy of placing confidence in confidence intervals",
    author = c(
      person("Richard D.", "Morey"),
      person("Rink", "Hoekstra"),
      person("Jeffrey N.", "Rouder"),
      person("Michael D.", "Lee"),
      person("Eric-Jan", "Wagenmakers")
    ),
    journal = "Psychonomic Bulletin & Review",
    year = 2016,
    volume = 23,
    number = 1,
    pages = "103--123",
    doi = "10.3758/s13423-015-0947-8"
  )

  murphy2025 <- bibentry(
    bibtype = "Article",
    title = "Nonsignificance misinterpreted as an effect's absence in psychology: Prevalence and temporal analyses",
    author = c(
      person("Stephen L.", "Murphy"),
      person("Raphael", "Merz"),
      person("Linda-Elisabeth", "Reimann"),
      person("Aurelio", "Fernández")
    ),
    journal = "Royal Society Open Science",
    year = 2025,
    volume = 12,
    number = 3,
    pages = "242167",
    doi = "10.1098/rsos.242167"
  )

  lakens2022 <- bibentry(
    bibtype = "Article",
    title = "Why P values are not measures of evidence",
    author = person("Daniël", "Lakens"),
    journal = "Trends in Ecology & Evolution",
    year = 2022,
    volume = 37,
    number = 4,
    pages = "289--290",
    doi = "10.1016/j.tree.2021.12.006"
  )

  guidance <- c(
    "For why a nonsignificant p value does not mean there is no evidence or support for a hypothesis, see:",
    format_ref(lakens2022),
    "For a comprehensive guide to common misinterpretations of p values, confidence intervals, and statistical power, see:",
    format_ref(greenland2016),
    "For the only fully correct definition of a confidence interval, and why the common alternatives above are incorrect, see:",
    format_ref(morey2016),
    "For evidence that 76-85% of psychology articles that discuss a nonsignificant finding misinterpret it as showing the effect is absent, see:",
    format_ref(murphy2025)
  )

  # summary_table ----
  # `misinterpreted` is NA (not FALSE) whenever no LLM judgment was made (no
  # LLM used, or this row's own extraction failed) -- na.rm = TRUE counts only
  # a CONFIRMED misinterpretation, never an unchecked row.
  summary_table <- dplyr::summarise(table,
    n_p_ci_statements = dplyr::n(),
    n_misinterpreted = sum(misinterpreted, na.rm = TRUE),
    .by = paper_id
  )

  # traffic_light ----
  if (nrow(stats_found) == 0) {
    tl <- "na"
  } else if (!llm_use()) {
    tl <- "yellow" # listed but not checked -- always needs a manual look
  } else if (llm_failed) {
    tl <- "fail"
  } else if (sum(table$misinterpreted %in% TRUE &
                 !table$misinterpretation_type %in% "nonsig_not_found") > 0) {
    tl <- "red"
  } else {
    tl <- "green"
  }

  # summary_text and report ----
  if (nrow(stats_found) == 0) {
    summary_text <- "No sentences interpreting a *p* value or confidence interval were detected."
    report <- summary_text
  } else if (tl == "fail") {
    summary_text <- "The LLM check for p-value/CI interpretation failed to run; no results could be extracted. This is not the same as finding no misinterpretations -- please check manually or re-run the check."
    report <- c(summary_text, collapse_section(guidance))
  } else {
    n_soft <- sum(table$misinterpreted %in% TRUE & table$misinterpretation_type %in% "nonsig_not_found")
    n_mis <- sum(table$misinterpreted, na.rm = TRUE) - n_soft
    summary_text <- if (!llm_use()) {
      sprintf(
        "We found %d sentence%s interpreting a *p* value or confidence interval; interpretation was not checked (no LLM used).",
        nrow(stats_found), plural(nrow(stats_found))
      )
    } else if (n_mis == 0) {
      sprintf(
        "We found %d sentence%s interpreting a *p* value or confidence interval, and none appeared to be misinterpreted.",
        nrow(stats_found), plural(nrow(stats_found))
      )
    } else {
      sprintf(
        "We found %d sentence%s interpreting a *p* value or confidence interval, of which %d may be misinterpreted.",
        nrow(stats_found), plural(nrow(stats_found)), n_mis
      )
    }
    if (llm_use() && n_soft > 0) {
      summary_text <- paste(summary_text, sprintf(
        "In %d more sentence%s, the wording ('no difference was found') could be read as saying the effect is absent; we suggest saying that no statistically significant difference was found.",
        n_soft, plural(n_soft)))
    }

    # Every judged sentence carries an explanation, not just the flagged ones
    # (see .p_ci_llm_judge()'s type spec) -- a correctly-worded sentence's own
    # "why this is fine" is exactly what lets a reader verify the green
    # traffic light rather than take it on faith, so show every judged row
    # here, not only the misinterpreted ones. Flagged rows are still sorted
    # first (then by confidence within each group) so the reader sees the
    # important cases before the routine ones.
    show_table <- table
    if (!is.null(show_table$misinterpreted)) {
      mis_rank <- ifelse(is.na(show_table$misinterpreted), 0, show_table$misinterpreted)
      conf_rank <- if ("confidence" %in% names(show_table)) show_table$confidence else rep(0, nrow(show_table))
      conf_rank[is.na(conf_rank)] <- 0
      show_table <- show_table[order(-mis_rank, -conf_rank), , drop = FALSE]
    }

    # confidence is used above to RANK rows, but is intentionally not shown in
    # the report table -- kept internal (still present in the returned
    # `table` object for anyone inspecting the module's raw output directly).
    show_cols <- intersect(c("stat_text", "expanded", "misinterpreted",
                             "misinterpretation_type", "explanation"),
                           names(show_table))
    show_report_table <- show_table[, show_cols, drop = FALSE]
    # the specific feedback for some misinterpretations follows the explanation
    if ("explanation" %in% show_cols && "feedback" %in% names(show_table)) {
      fb <- !is.na(show_table$feedback)
      show_report_table$explanation[fb] <- paste(show_report_table$explanation[fb], show_table$feedback[fb])
    }
    if ("misinterpreted" %in% show_cols) {
      # Colour the TRUE/FALSE value itself so it reads at a glance -- red for
      # a flagged misinterpretation, green for a sentence judged correct.
      # Matches ref_accuracy.R's own red (#c00) convention elsewhere in this
      # package; escape = FALSE is scroll_table()'s own default, which is
      # what lets this raw HTML render instead of showing as literal text.
      mis <- show_report_table$misinterpreted
      show_report_table$misinterpreted <- dplyr::case_when(
        is.na(mis) ~ NA_character_,
        mis ~ "<span style=\"color:#c00\">misinterpreted</span>",
        TRUE ~ "<span style=\"color:#080\">correctly interpreted</span>"
      )
    }
    colnames(show_report_table) <- c("Statistic", "Sentence", "Misinterpreted", "Type",
                                     "Explanation")[seq_along(show_cols)]

    report <- c(
      report_text,
      if (nrow(show_report_table) > 0)
        scroll_table(show_report_table, colwidths = c(.1, .45, .15, .1, .2), maxrows = 10),
      collapse_section(guidance)
    )
  }

  # return a list ----
  list(
    table = table,
    summary_table = summary_table,
    na_replace = c(n_p_ci_statements = 0, n_misinterpreted = 0),
    traffic_light = tl,
    summary_text = summary_text,
    report = report
  )
}

# LLM interpretation judgment ----

# Version 5g: the same categories as version 5f, each point made once. The
# text of nonsig_absence is not part of a prompt (the absence check defines it).
.p_ci_categories <- function() {
  c(
    ci_prob_of_parameter = "defines the confidence level as the probability that the true (fixed) population parameter lies within the interval. Signalled by defining words: 'the 95% CI = [0.12, 0.45] means there is a 95% probability that the true effect size falls within this range', 'X% CI, i.e. an X% chance'. Wrong because a confidence level describes the long-run behaviour of the procedure across repeated samples; it gives no probability for a fixed parameter or for a single interval.",
    ci_confidence_in_realized_interval = "the same error, but drawn as an inference from an interval already reported. Signalled by 'therefore', 'so' or 'thus': 'the 95% CI was [1.2, 3.8]; there is therefore a 95% chance the true mean lies between 1.2 and 3.8', 'we can be 95% confident that this interval contains the true value'. The wording decides between these two categories, not whether the bounds are given; if it cannot be decided, choose ci_prob_of_parameter.",
    ci_representativeness = "treats the confidence level as measuring how representative the sample is of the population: 'a 95% confidence level means there is a 95% chance the sample is representative'.",
    ci_property_of_sample = "treats the confidence interval as describing the sample itself (such as its variability), not as an inference about the population parameter: 'the narrow 95% CI shows the sample had low variability'.",
    ci_vague = "defines or describes what a confidence interval is without stating that the confidence level refers to the repeated-sampling procedure that generated the interval, for all possible values of the parameter: 'a confidence interval gives a plausible range for the parameter'.",
    p_null_true = "treats the p value as the probability that the null hypothesis is true, or its complement as the probability that the alternative hypothesis is true: 'p = .03 means there is only a 3% chance the null hypothesis is correct', 'a p-value of .03 indicates a 97% probability that the alternative hypothesis is correct'.",
    p_due_to_chance = "treats the p value as the probability that the result occurred by chance or is a coincidence: 'such a small p-value strongly suggests the observed correlation is not a coincidence'. Wrong because the p value is calculated assuming that the null hypothesis is true.",
    p_data_given_null_incomplete = "defines the p value as the probability of the observed data given the null hypothesis, and leaves out 'or more extreme data'.",
    p_alpha_error_of_result = "treats alpha or the p value as the probability that this specific significant finding is wrong or a false positive: 'p < .05 means there is less than a 5% chance this result is a false positive', 'we can be 95% confident this specific effect is real'. Wrong because alpha is the long-run Type I error rate of the procedure under the null hypothesis.",
    nonsig_absence = "treats a nonsignificant p value, or a confidence interval that includes the null value, as showing that the effect is absent or that conditions or groups are the same.",
    p_no_evidence = "treats a nonsignificant p value as showing that the data provide no evidence or no support for a hypothesis: 'there was no evidence for an effect (p = .21)', 'hypothesis 2 was not supported (p = .21)', 'did not receive support'. Wrong because the data can still provide some evidence for a hypothesis, and p values are not measures of evidence.",
    p_other = "any other incorrect statement of what the p value itself is or means, such as 'the probability of incorrectly rejecting the null hypothesis'. Conclusions about the size or importance of an effect are not p_other."
  )
}

# p values in a text: the matched text, comparator and number ("p", "P", "ps",
# "p's"; a leading zero may be left out)
.p_ci_p_values <- function(s) {
  pattern <- "\\b[pP]('?s)?\\s*(<|=|≤|>|≥)\\s*0?\\.\\d+"
  m <- regmatches(s, gregexpr(pattern, s, perl = TRUE))[[1]]
  if (!length(m)) return(data.frame(match = character(0), comp = character(0), value = numeric(0)))
  data.frame(match = m,
             comp = sub("^[pP]('?s)?\\s*(<|=|≤|>|≥).*$", "\\2", m, perl = TRUE),
             value = as.numeric(sub("^.*?(0?\\.\\d+)$", "\\1", m, perl = TRUE)))
}

# significant at .05: "p < .05", "p <= .05", "p = .049"; nonsignificant:
# "p = .05" or above, "p > .05"; NA when the text cannot tell ("p > .01")
.p_ci_p_sig <- function(comp, value) {
  ifelse((comp %in% c("<", "≤") & value <= .05) | (comp == "=" & value < .05), TRUE,
         ifelse((comp == "=" & value >= .05) | (comp %in% c(">", "≥") & value >= .05), FALSE, NA))
}

# the statistic of interest with each p value labelled
.p_ci_label_stat <- function(stat_text) {
  vapply(stat_text, function(s) {
    p <- .p_ci_p_values(s)
    if (!nrow(p)) return(s)
    sig <- .p_ci_p_sig(p$comp, p$value)
    lab <- ifelse(is.na(sig), "", ifelse(sig, " [significant]", " [nonsignificant]"))
    pos <- gregexpr("\\b[pP]('?s)?\\s*(<|=|≤|>|≥)\\s*0?\\.\\d+", s, perl = TRUE)[[1]]
    ends <- pos + attr(pos, "match.length") - 1
    for (i in rev(seq_along(pos))) {
      s <- paste0(substr(s, 1, ends[i]), lab[i], substr(s, ends[i] + 1, nchar(s)))
    }
    s
  }, character(1), USE.NAMES = FALSE)
}

# TRUE when every p value of interest is significant (and there is at least
# one, and no "ns"): an absence claim in the text is then about another result
.p_ci_all_sig <- function(stat_text) {
  vapply(stat_text, function(s) {
    p <- .p_ci_p_values(s)
    if (!nrow(p) || grepl("\\bn\\.?s\\.?\\b", s)) return(FALSE)
    all(.p_ci_p_sig(p$comp, p$value) %in% TRUE)
  }, logical(1), USE.NAMES = FALSE)
}

# the input as both checks see it
.p_ci_judge_input <- function(stats_found) {
  paste0("<statistic_of_interest>", .p_ci_label_stat(stats_found$stat_text), "</statistic_of_interest>\n",
         "<sentence>", stats_found$sentence, "</sentence>\n",
         "<next_sentence>", stats_found$next_sentence, "</next_sentence>")
}

# Version 5g (23 December 2026): the rules and example sentences of version 5f
# in another structure, following published prompting guidance (OpenAI's guides
# for reasoning models and GPT-4.1, the Harmony format of gpt-oss, and
# Anthropic's guide):
#   - every rule is stated once (version 5f repeated the forms in the scope,
#     the definitions and the steps)
#   - the forms are defined in the order in which they are checked
#   - lists instead of long sentences; the words that keep the statistical
#     meaning, and the rule for 'but not B', have a section of their own
#   - the examples are grouped by the form they show
#   - both checks use the same headings; XML tags mark only the input
#   - one example was labelled none although it has a significance word; it is
#     now under significance (not flagged in either case)
# The history of the rules is in the comments of versions 3 to 5f.
.p_ci_v5_prompts <- function() {
  cats <- .p_ci_categories()
  def_cats <- setdiff(names(cats), "nonsig_absence")
  lines <- function(...) paste(c(...), collapse = "\n")
  cat_lines <- function(prefix) {
    k <- grep(prefix, def_cats, value = TRUE)
    sprintf("- %s: %s", k, cats[k])
  }

  input_desc <- c(
    "# Input",
    "- <statistic_of_interest>: the statistic to judge. Each p value in it is labelled [significant] or [nonsignificant] at the .05 level; a confidence interval has no label. It may list several statistics separated by ';', all reported in the same sentence.",
    "- <sentence>: the sentence that reports the statistic (the first sentence).",
    "- <next_sentence>: the sentence after it; it can be empty.",
    "",
    "The text comes from PDF conversion and can contain small errors ('diference' for 'difference'). Read words by their intended meaning."
  )

  absence <- lines(
    "# Task",
    "You check scientific text for one error: reading a nonsignificant result as showing that an effect is absent, or that groups or conditions are the same. A nonsignificant result only means that the test did not reject the null hypothesis; the data remain compatible with an effect.",
    "Quote the relevant words and classify the form of the claim. Do not give a verdict: it follows from your answers. Other misinterpretations are judged by a separate check.",
    "",
    input_desc,
    "",
    "# What to judge",
    "- Judge only claims about the statistic of interest, and only when it is nonsignificant: a p value labelled [nonsignificant], or a confidence interval that includes the null value (0 for a difference, 1 for a ratio).",
    "- The claim is usually in the first sentence. Use the next sentence only for a conclusion built on this same result.",
    "- Ignore claims about other results, even when those claims are wrong.",
    "- A sentence often describes several results in different words. Judge every phrase that describes a nonsignificant statistic of interest on its own.",
    "",
    "# Significance words",
    "These words keep the statistical meaning of a result: 'significant', 'significantly', 'non-significant', 'insignificant', 'statistically', 'reliable', 'reliably', 'robust', 'reject the null'.",
    "- A significance word counts only for the phrase or conclusion that contains it. It does not make another phrase, or a conclusion that follows, correct.",
    "- A short phrase such as 'but not B', 'but not in B', 'whereas B did not' or 'not in B' takes the wording of the clause it continues. After 'was significant in A' or 'differed significantly in A' it has a significance word. After 'differed in A' or 'was associated with A' it has none.",
    "",
    "# Forms",
    "Check the forms in this order. The answer is the first form that applies to any phrase or conclusion.",
    "",
    "1. conclusion: a further claim, built on this nonsignificant result and without a significance word, that says or needs that the effect is absent or the groups are the same.",
    "   - It follows words such as 'showing that', 'confirming', 'indicating', 'ensuring', 'suggesting' or 'meaning that', or is in the next sentence.",
    "   - Claims that need the effect to be absent: the randomisation worked, the test is reliable, the groups were comparable, the adaptation is reversible.",
    "   - Not a conclusion of this kind: a claim that an effect exists, or a claim drawn from a Bayes factor.",
    "",
    "2. absence: a phrase without a significance word that states as a fact that there is no effect, no difference or no relation, or that things are the same. The word 'absent' is not needed.",
    "   - No effect: 'X had no effect on Y', 'there was no effect in condition B', 'X did not predict Y', 'X was unaffected by Y', 'the effect disappeared'.",
    "   - No difference: 'the groups did not differ', 'H was not different between samples', 'survival did not vary among crosses', 'there were no differences between the conditions'.",
    "   - No relation: 'X was not related to Y', 'the measures were uncorrelated', 'X did not depend on Y'.",
    "   - The same: 'values were similar or comparable', 'a similar decrease', 'the groups were matched, balanced or controlled for age', 'scores remained stable', 'X remained unchanged', 'seen with equal frequency in A and B', 'A evoked X similarly to B', 'the difference was similar to that in study 1'.",
    "   - A variable, group or treatment as the subject: 'the treatment showed no difference', 'reaction time showed no change'.",
    "   - No large, substantial, meaningful, marked, considerable or clear effect or difference: a nonsignificant result does not show that an effect is not large.",
    "   - An assumption holds or a model fits, based on a nonsignificant test of model fit, heterogeneity, normality, equal variances, sphericity, publication bias or another assumption: 'the model described the data well', 'the residuals were normally distributed', 'the variances were equal', 'the studies were homogeneous', 'the assumption of sphericity was met'. Such a test only fails to show a deviation.",
    "",
    "3. not_found: a phrase without a significance word that says the study, the authors, the analysis or the test did not find, observe, show, reveal, detect or see the effect: 'no difference was found', 'we observed no correlation', 'the ANOVA did not show any effect', 'the analysis did not reveal an effect', 'we failed to detect an association', 'an effect was found for A but not for B'.",
    "",
    "4. significance: the phrases have a significance word, or say that an effect exists but is small or weak: 'the groups did not differ significantly', 'no significant difference was found', 'not statistically different', 'the differences were insignificant', 'the effect was not robust', 'we cannot reject the null hypothesis', 'significant for A but not for B', 'heterogeneity was not significant'.",
    "",
    "5. none: no claim about the statistic of interest beyond its numbers, such as a fit statistic that is only reported.",
    "",
    "# Out of scope",
    "Set out_of_scope to TRUE when the claim rests on one of these:",
    "- a result called a 'trend', a 'tendency' or 'marginal(ly) significant' (another check covers this)",
    "- an equivalence test (TOST)",
    "- a confidence interval said to exclude meaningful effects, or to be narrow or tight around the null value",
    "- a Bayes factor or credible interval from which the claim is explicitly drawn ('the Bayes factor supported the null hypothesis'). A Bayes factor that is only reported next to the p value, while the text itself states the absence, does not put the claim out of scope.",
    "",
    "# Steps",
    "Work in this order, and write each step in your reasoning.",
    "1. Find every phrase that describes the result of a nonsignificant statistic of interest. There can be several, separated by commas, semicolons or 'and'.",
    "2. Find any further claim the authors base on that result, in the first or the next sentence.",
    "3. Decide whether these claims are about the statistic of interest.",
    "4. Go through the forms from 1 to 5 and stop at the first that applies.",
    "5. Decide whether the claim is out of scope.",
    "",
    "# Examples",
    "conclusion:",
    "- 'Accuracy did not differ significantly between the groups (p = .41), confirming that both groups were equally skilled.'",
    "- 'The interaction was not significant (F < 1, p = .80), suggesting no differential effect of condition.'",
    "- 'Training significantly improved recall in adults (p = .01) but not in children (p = .38), meaning that training only works after childhood.'",
    "- 'Recall was significantly higher in adults (p = .01) but not in children (p = .38). The absence of an effect in children reflects their short attention span.'",
    "",
    "absence:",
    "- 'Accuracy did not differ between the groups (p = .41).'",
    "- 'Accuracy did not differ between the groups (p = .41, BF01 = 4.2).'",
    "- 'Accuracy showed no difference between the groups (p = .41).'",
    "- 'Accuracy was comparable in both groups (p = .41).'",
    "- 'There was no substantial difference in accuracy between the groups (p = .41).'",
    "- 'Recall differed between adults and teens (p = .01), but not between teens and children (p = .38).'",
    "- 'Accuracy did not differ significantly (p = .30), and speed remained unchanged (p = .40).' (the second phrase)",
    "- 'Errors were similar in both tasks (p = .52), and the interaction was not significant (p = .61).' (the first phrase)",
    "- 'Age did not predict recall (p = .72) and had a non-significant effect on speed (p = .95).' (the first phrase)",
    "- 'The residuals were normally distributed (Shapiro-Wilk, p = .34).'",
    "- 'The two-factor model described the scores well, chi-square(12) = 14.1, p = .29.'",
    "",
    "not_found:",
    "- 'No difference in accuracy was found between the groups (p = .41).'",
    "- 'The ANOVA did not reveal an effect of group (p = .41).'",
    "",
    "significance:",
    "- 'No significant difference in accuracy was found between the groups (p = .41).'",
    "- 'Accuracy did not differ significantly between the groups (p = .41).'",
    "- 'Accuracy did not differ significantly (p = .41). This suggests that training did not significantly improve accuracy.'",
    "- 'Accuracy did not differ significantly (p = .41), and the Bayes factor supported the null hypothesis (BF01 = 4.2).'",
    "- 'Accuracy did not differ significantly (p = .12). These results show that the tasks differ in difficulty.' (the further claim says that an effect exists)",
    "- 'Neither the main effect (p = .30) nor the interaction (p = .45) was significant.'",
    "- 'Training significantly improved recall in adults (p = .01) but not in children (p = .38).'",
    "- 'Recall was significantly higher in adults (p = .01) and teens (p = .02), but not in children (p = .38).'",
    "- 'The effect was small and not significant (d = 0.10, p = .30).'",
    "- 'The Shapiro-Wilk test was not significant (p = .34).'",
    "",
    "none:",
    "- 'Reaction times were 512 ms and 518 ms (p = .44).'",
    "- 'Fit of the two-factor model: chi-square(12) = 14.1, p = .29, CFI = .98.'",
    "",
    "out_of_scope TRUE:",
    "- 'There was a marginal effect of group (p = .07).'",
    "",
    "# Answer",
    "Answer each field, in this order:",
    "- reported_result: the exact words of the phrase that decided the form, or an empty string.",
    "- conclusion: the exact words of a further claim based on the result, or an empty string.",
    "- about_statistic_of_interest: TRUE if the claims are about the statistic of interest.",
    "- claim_form: conclusion, absence, not_found, significance or none.",
    "- out_of_scope: TRUE if the claim rests on something listed under Out of scope.",
    "- explanation: one sentence on why, naming the statistic or comparison the deciding phrase belongs to.",
    "- confidence: from 0 (a guess) to 1 (certain)."
  )

  definition <- lines(
    "# Task",
    "You check whether a sentence from a scientific manuscript correctly defines or uses what a p value or a confidence interval (CI) means. An error counts only when it fits one of the categories below.",
    "Claims that an effect is absent, that groups or conditions are the same, or that a model fits, because a result is nonsignificant, are judged by a separate check. Do not judge them here.",
    "",
    input_desc,
    "",
    "# What to judge",
    "- Judge only claims about the statistic of interest. Read and judge the first sentence's own wording first. Use the next sentence only for a conclusion drawn from that same result.",
    "- Ignore claims about any other p value, test or comparison in the text, even when those claims are wrong. When the statistic of interest is significant, a claim of no effect elsewhere in the text is about another result.",
    "- When several statistics are listed, judge them together: misinterpreted is TRUE if at least one of them is misinterpreted, even if the others are reported correctly.",
    "",
    "# Categories: confidence intervals",
    cat_lines("^ci_"),
    "",
    "# Categories: p values",
    cat_lines("^p_"),
    "",
    "# Not a misinterpretation",
    "Set misinterpreted to FALSE in these cases:",
    "- The text only reports the statistic, without a claim about what it means: 'M = 0.49, 95% CI [0.40, 0.58]'.",
    "- The text uses informal language, or words such as 'confidence interval' or 'significant', without making the specific wrong claim of a category: 'nonoverlapping confidence intervals indicate a significant difference'.",
    "- The text draws a broader conclusion, about the size or importance of an effect: 'this shows a strong effect'.",
    "- The matter is one of reporting: a result with p = .05 called significant (or another mismatch between a p value and its label), or a confidence interval called 'statistically significant' because it excludes the null value.",
    "- A nonsignificant result is called a 'trend' or 'marginally significant' (another check covers this).",
    "- A claim that an effect is absent is supported by an equivalence test (TOST), or by a confidence interval said to exclude meaningful effects or to be narrow or tight around the null value.",
    "- The p or the interval is not the result of a statistical test that the text interprets:",
    "   - 'p' is a probability or proportion in a model, design or simulation ('each cell has a probability p = 0.5 of expressing the gene')",
    "   - the coverage of confidence intervals in a description of a method or simulation",
    "   - an interval of a permutation or simulated distribution",
    "   - a p value threshold used to select a model",
    "   - a significance label such as 'n.s.' or '*' in a table or figure legend",
    "",
    "# Steps",
    "1. Quote the exact claim about what the statistic of interest means. If there is none, misinterpreted is FALSE.",
    "2. Check the cases under Not a misinterpretation.",
    "3. Check whether the logical structure of the quoted claim, not only its vocabulary or topic, matches a category. When this is uncertain, choose FALSE and give a lower confidence.",
    "",
    "# Answer",
    "Answer each field, in this order:",
    "- quoted_claim: the exact words of the claim, or an empty string.",
    "- misinterpreted: TRUE or FALSE.",
    "- misinterpretation_type: one of the categories, or null when misinterpreted is FALSE.",
    "- explanation: one sentence on why. When several statistics are listed, name the one the problem belongs to.",
    "- confidence: from 0 (a guess) to 1 (certain)."
  )
  list(absence = absence, definition = definition, def_cats = def_cats)
}

.p_ci_type_spec_absence <- function() {
  ellmer::type_object(
    reported_result = ellmer::type_string("The exact words that report the result of the statistic of interest, or an empty string."),
    conclusion = ellmer::type_string("The exact words of a further claim the authors base on that result, in the first or the next sentence, or an empty string if there is none."),
    about_statistic_of_interest = ellmer::type_boolean("TRUE if the claims are about the statistic of interest."),
    claim_form = ellmer::type_enum(c("significance", "not_found", "absence", "conclusion", "none"),
      description = "significance: the words keep 'significant', 'statistically', 'reliably', 'robust' or 'reject the null'; not_found: says the study or test did not find, observe, show or detect the effect, without such a word; absence: states as a fact that the effect is absent or groups are the same; conclusion: builds a conclusion that needs the effect to be absent; none: no claim beyond the numbers."),
    out_of_scope = ellmer::type_boolean("TRUE if the claim rests on something listed under out_of_scope."),
    explanation = ellmer::type_string("One sentence on why."),
    confidence = ellmer::type_number("From 0 (a guess) to 1 (certain).")
  )
}

.p_ci_type_spec_definition <- function(def_cats) {
  ellmer::type_object(
    quoted_claim = ellmer::type_string(
      "The exact substring of the text that makes a claim about what the statistic of interest means or shows (not just reports its value). Empty string if the text makes no such claim about the statistic of interest -- in that case misinterpreted must be FALSE."
    ),
    misinterpreted = ellmer::type_boolean(
      "TRUE only if quoted_claim's specific wording matches the logical structure of one of the misinterpretation categories below -- not merely its topic or vocabulary. A sentence that uses CI/p-value words (e.g. 'confidence interval', 'significant') without making the wrong logical claim those categories describe is not a misinterpretation, even if a category sounds topically related. When genuinely uncertain whether quoted_claim fits a category's exact logical structure, prefer FALSE over forcing a near-fit label. FALSE if the sentence's claim about what the statistic means is technically correct, or if the sentence does not actually define/interpret the statistic at all (e.g. it only reports the number with no claim about what it means)."
    ),
    misinterpretation_type = ellmer::type_enum(
      c(def_cats, NA),
      description = "The specific kind of misinterpretation, if misinterpreted is TRUE, else null. Must be justified by quoted_claim's own logical structure, not by topical/vocabulary overlap with the category's wording.",
      required = FALSE
    ),
    explanation = ellmer::type_string(
      "A one-sentence explanation of why quoted_claim specifically (not the category's own definition text) is or is not technically correct."
    ),
    confidence = ellmer::type_number(
      "Your confidence that misinterpreted and misinterpretation_type are correct, from 0 (a guess) to 1 (certain). Reserve values above 0.8 for cases where quoted_claim unambiguously matches the category's logical structure; use a lower value for a borderline or debatable call."
    )
  )
}

# one check: structured output, or prompt-instructed JSON when the provider
# rejects structured output (the same fallback as version 1)
.p_ci_run_check <- function(rows, system_prompt, type, fields, seed) {
  res <- tryCatch(
    llm(text = rows, system_prompt = system_prompt, type = type, text_col = "judge_input",
        model = llm_model(), params = list(seed = seed)),
    error = function(e) NULL
  )
  all_failed <- is.null(res) || (".error" %in% names(res) && all(vapply(res$.error, isTRUE, logical(1))))
  if (!all_failed) {
    return(list(table = res, model = attr(res, "llm")$model, structured = TRUE))
  }
  preface <- paste0(system_prompt, "\n\nReturn a JSON object with the keys ",
                    paste(sprintf('"%s"', fields), collapse = ", "), ", bracketed by ```json and ```.")
  res <- llm(text = rows, system_prompt = preface, text_col = "judge_input",
             model = llm_model(), params = list(seed = seed)) |> json_expand()
  for (f in setdiff(fields, names(res))) res[[f]] <- NA
  list(table = res, model = attr(res, "llm")$model, structured = FALSE)
}

.p_ci_llm_judge <- function(stats_found, seed) {
  if (!all(c("sentence", "next_sentence") %in% names(stats_found))) {
    stop("This version of the judging step needs the columns 'sentence' and 'next_sentence'", call. = FALSE)
  }
  pr <- .p_ci_v5_prompts()
  stats_found$judge_input <- .p_ci_judge_input(stats_found)
  stats_found$.row <- seq_len(nrow(stats_found))
  stats_found$absence_checked <- !.p_ci_all_sig(stats_found$stat_text)
  as_lgl <- function(x) as.logical(x)

  # definition check: every sentence
  def_fields <- c("quoted_claim", "misinterpreted", "misinterpretation_type", "explanation", "confidence")
  d <- .p_ci_run_check(stats_found, pr$definition, .p_ci_type_spec_definition(pr$def_cats), def_fields, seed)
  dt <- d$table
  def <- data.frame(.row = dt$.row,
                    def_misinterpreted = as_lgl(dt$misinterpreted),
                    def_type = as.character(dt$misinterpretation_type),
                    def_quoted_claim = as.character(dt$quoted_claim),
                    def_explanation = as.character(dt$explanation),
                    def_confidence = suppressWarnings(as.numeric(dt$confidence)),
                    .reasoning_definition = if (".reasoning" %in% names(dt)) dt$.reasoning else NA_character_)
  def$def_type[is.na(def$def_misinterpreted) | !def$def_misinterpreted] <- NA_character_
  # version 5: p_no_evidence only for a claim worded with 'evidence' or
  # 'support'; other no-effect wording is the absence check's business
  # (4 of the 5 wrong categories in Daniel Lakens's coding of version 4)
  no_word <- def$def_type %in% "p_no_evidence" &
    !grepl("\\bevidence\\b|\\bsupport", def$def_quoted_claim, ignore.case = TRUE)
  def$def_misinterpreted[no_word] <- FALSE
  def$def_type[no_word] <- NA_character_

  # absence check: only sentences whose statistic is not entirely significant
  abs_rows <- stats_found[stats_found$absence_checked, , drop = FALSE]
  abs_fields <- c("reported_result", "conclusion", "about_statistic_of_interest", "claim_form",
                  "out_of_scope", "explanation", "confidence")
  structured <- d$structured
  if (nrow(abs_rows) > 0) {
    a <- .p_ci_run_check(abs_rows, pr$absence, .p_ci_type_spec_absence(), abs_fields, seed)
    at <- a$table
    structured <- structured && a$structured
    form <- tolower(trimws(as.character(at$claim_form)))
    form[!form %in% c("significance", "not_found", "absence", "conclusion", "none")] <- NA
    concl <- trimws(as.character(at$conclusion))
    reported <- trimws(as.character(at$reported_result))
    # the claim shown: the conclusion when the form is 'conclusion', else the report
    shown <- ifelse(form %in% "conclusion" & !is.na(concl) & nzchar(concl), concl, reported)
    abs <- data.frame(.row = at$.row,
                      abs_quoted_claim = shown,
                      abs_reported_result = reported,
                      abs_conclusion = concl,
                      abs_about_statistic = as_lgl(at$about_statistic_of_interest),
                      abs_claim_form = form,
                      abs_out_of_scope = as_lgl(at$out_of_scope),
                      abs_explanation = as.character(at$explanation),
                      abs_confidence = suppressWarnings(as.numeric(at$confidence)),
                      .reasoning_absence = if (".reasoning" %in% names(at)) at$.reasoning else NA_character_)
  } else {
    abs <- data.frame(.row = integer(0))
  }

  table <- dplyr::left_join(stats_found, def, by = ".row")
  table <- dplyr::left_join(table, abs, by = ".row")
  for (k in c("abs_about_statistic", "abs_out_of_scope")) {
    if (!k %in% names(table)) table[[k]] <- NA
  }
  for (k in c("abs_quoted_claim", "abs_reported_result", "abs_conclusion", "abs_claim_form", "abs_explanation", ".reasoning_absence")) {
    if (!k %in% names(table)) table[[k]] <- NA_character_
  }
  if (!"abs_confidence" %in% names(table)) table$abs_confidence <- NA_real_

  # the absence verdict from the answers, decided in R
  # version 5: flagged when the claim about the statistic states an absence or
  # builds a conclusion on one, and is not out of scope; NA when the form is
  # missing, so the sentence is asked again
  # version 5c: two fixed checks on the quoted words (Daniel Lakens's rules):
  # a conclusion that keeps a significance word is correct, and a claim worded
  # as a trend or marginal result is out of scope
  sig_words <- "signific|statistic|reliab|robust|reject"
  concl_sig <- table$abs_claim_form %in% "conclusion" &
    grepl(sig_words, table$abs_conclusion, ignore.case = TRUE)
  trendy <- grepl("marginal|\\btrend|tendenc", paste(table$abs_reported_result, table$abs_conclusion),
                  ignore.case = TRUE)
  table$abs_out_of_scope <- table$abs_out_of_scope | trendy
  table$abs_claim_form[concl_sig] <- "significance"
  table$abs_flag <- ifelse(!table$absence_checked, FALSE,
    ifelse(is.na(table$abs_claim_form), NA,
      table$abs_about_statistic & table$abs_claim_form %in% c("not_found", "absence", "conclusion") &
        !table$abs_out_of_scope))

  # combined verdict: NA when a check this sentence needed has no answer
  table$misinterpreted <- table$abs_flag | table$def_misinterpreted
  table$misinterpreted[is.na(table$def_misinterpreted) | is.na(table$abs_flag)] <- NA
  use_abs <- table$abs_flag %in% TRUE
  use_def <- !use_abs & table$def_misinterpreted %in% TRUE
  table$misinterpretation_type <- ifelse(use_abs,
    ifelse(table$abs_claim_form %in% "not_found", "nonsig_not_found", "nonsig_absence"),
    ifelse(use_def, table$def_type, NA_character_))
  # Claims worded with 'evidence' or 'support' are p_no_evidence, not
  # nonsig_absence (Daniel Lakens, 15 November 2026). The absence check also
  # flags some of them; the category then follows the definition check, or
  # the wording of the quoted claim. Which sentences are flagged is unchanged.
  no_evid <- use_abs & grepl("\\bevidence\\b|\\bsupport", table$abs_quoted_claim, ignore.case = TRUE)
  table$misinterpretation_type[no_evid] <- "p_no_evidence"
  # the reported claim, explanation and confidence come from the check that
  # flagged the sentence; otherwise from the absence check when it ran
  from_abs <- use_abs | (!use_def & table$absence_checked)
  table$quoted_claim <- ifelse(from_abs, table$abs_quoted_claim, table$def_quoted_claim)
  table$explanation <- ifelse(from_abs, table$abs_explanation, table$def_explanation)
  table$confidence <- ifelse(from_abs, table$abs_confidence, table$def_confidence)
  # specific feedback chosen by Daniel Lakens (15 November 2026) for a
  # no-evidence claim, and for an absence claim worded as similarity
  fb_evidence <- paste(
    "Non-significant p-values do provide some evidence or support for a hypothesis. P-values are not",
    "useful measures of evidence, and if you want to quantify evidence or support, consider reporting",
    "a likelihood-based statistic."
  )
  fb_similar <- paste(
    "Using words such as similar or comparable stresses the possibility that two numbers are the same,",
    "when their confidence intervals often do not exclude more substantial differences. Replace the",
    "statement with one that does more justice to the remaining uncertainty in the data."
  )
  fb_not_found <- paste(
    "Saying that no effect or difference was found can be defensible, because it describes the outcome",
    "of the test. But readers often take it to mean that there is no effect. Write 'no statistically",
    "significant difference was found', so it is clear that the test did not reject the null hypothesis,",
    "not that the effect is absent."
  )
  table$feedback <- ifelse(table$misinterpretation_type %in% "p_no_evidence", fb_evidence,
    ifelse(table$misinterpretation_type %in% "nonsig_not_found", fb_not_found,
    ifelse(table$misinterpretation_type %in% "nonsig_absence" &
             grepl("similar|comparabl|equally", table$quoted_claim, ignore.case = TRUE),
           fb_similar, NA_character_)))
  table$.reasoning <- paste0("[absence check] ", ifelse(table$absence_checked, table$.reasoning_absence, "(not run: every p value significant)"),
                             "\n\n[definition check] ", table$.reasoning_definition)
  table$.row <- NULL
  table$.error <- NULL
  table$.error_msg <- NULL

  failed <- nrow(stats_found) > 0 && all(is.na(table$misinterpreted))
  list(table = table, model = d$model, structured = structured, failed = failed)
}
