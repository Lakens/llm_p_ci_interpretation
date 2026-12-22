# Instructions for the blind review of the final test set

You are judging 90 sentences from scientific papers: for each, decide whether the text misinterprets the statistic of interest (a p value or confidence interval), and if so, which category applies. You are making a reference against which an automated check will be scored, so judge each sentence carefully and independently.

Read fully:
- the category definitions: `categories_v4.md` (in this folder)
- your sentences: `test_blind_partNN.csv` (NN is given in your task)
  Columns: rowid, database, statistic_of_interest (each p value labelled [significant] or [nonsignificant] at .05; a confidence interval has no label), sentence (the sentence that reports the statistic), next_sentence (the sentence after it; may be empty).

Rules decided by the researcher (they take precedence over categories_v4.md where they differ):
1. Only the statistic of interest counts. A claim about a different p value or result in the text is not a misinterpretation of this statistic. When every statistic of interest is significant, an absence or no-evidence claim elsewhere is about another result.
2. Judge the first sentence ('sentence') first. Use next_sentence only if it draws a conclusion from that same result.
3. nonsig_absence: a nonsignificant result (or a confidence interval that includes the null value: 0 for a difference, 1 for a ratio) read as showing the effect is absent or effectively zero, or that groups/conditions are the same or almost the same: 'no effect', 'no difference', 'did not differ', 'not associated with', 'did not predict', 'did not change', 'is independent of', 'the same', 'identical', and also 'similar', 'comparable', 'equally X'. An absence claim in the first sentence counts even when the statistic follows it in brackets ('reading speed did not depend on font size (p = .41)').
4. p_no_evidence: a nonsignificant result read as no evidence or no support for a hypothesis: 'there was no evidence for an effect', 'we found no evidence of', 'the hypothesis was not supported', 'did not receive support'. Claims with 'evidence'/'support' wording go here, not to nonsig_absence.
5. Correct language, not a misinterpretation: wording that keeps 'significant(ly)', 'statistical(ly)' or 'reliably' ('no significant difference', 'did not differ significantly', 'no statistical difference', 'did not differ reliably', 'not significant', 'p > .05'); 'significant ... but not for B' (the 'significant' carries over to B); wording about what was found, detected, revealed or shown ('was not found', 'was not detected', 'did not show') -- except 'evidence'/'support' wording, which is rule 4; saying the effect may exist but be too small to detect.
6. A claim that the effect is small, weak, or unlikely to be large is not an absence claim.
7. Out of scope (not a misinterpretation): calling a result a 'trend' or 'marginally significant'; nonsignificant model-fit or heterogeneity tests used to choose or justify a model; absence claims supported by a Bayes factor, an equivalence test, a credible or highest-density interval, or a confidence interval said to exclude meaningful effects or to be narrow or tight around the null.
8. The other categories in categories_v4.md (what a p value or CI means: ci_*, p_null_true, p_due_to_chance, p_data_given_null_incomplete, p_alpha_error_of_result, p_other) apply only to an actual claim about what the statistic means; merely reporting a statistic, or conclusions about the size or importance of an effect, are not misinterpretations.
9. Text garbled by PDF conversion is read by its evident intended meaning.
If a sentence is genuinely borderline under these rules, mark it borderline rather than forcing it.

Write a CSV (UTF-8, header row, quote every text field) to `test_claude_partNN.csv` in this folder, with one row per input row and exactly these columns:
rowid, misinterpreted (TRUE/FALSE), category (a category name, or NA), certainty (clear/borderline), quoted_claim (the exact words that decide it, or empty), why (one sentence, for TRUE or borderline rows; may be empty otherwise).

Do not change any other file. Do not run R tests. Reply briefly with: the number of TRUE by category, and the number of borderline rows.
