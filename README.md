# llm_p_ci_interpretation

Development and validation of `stat_p_ci_interpretation`, a Metacheck module
that uses a language model (LLM) to judge whether a sentence reporting a *p*
value or confidence interval interprets that statistic correctly. The module's
source is `stat_p_ci_interpretation.R` in this repository (version 4, see
below); it is not yet part of `metacheck-new`.

## Where this stands (15 November 2026)

### What was done in round 2

- **Sentences from 18 paper databases** (BMC Medicine, BMC Oral Health,
  Collabra, Ecology and Evolution, eLife, Frontiers, IJOS, i-Perception, JDM,
  JOC, JSSM, Nature Communications, Open Mind, PLOS Biology, PLOS Medicine,
  PLOS ONE, Psychological Science, SCAN).
- **Two separate samples, drawn from different papers:**
  - a development set of 3,600 sentences, in 10 batches of 360; batches 1–3
    were used;
  - a held-out test set of 3,600 sentences, judged only once, at the end.
- **The prompt was rebuilt in four versions**, guided by published prompting
  advice (OpenAI and Anthropic guides; research on instruction following and on
  splitting judgments into yes/no questions). Every rule about what counts as
  a misinterpretation was decided by Daniel Lakens, one at a time.
  - Version 1 is the original single prompt.
  - Version 4 is the current module.
  - The intermediate versions are kept as `stat_p_ci_interpretation_v2.R`,
    `_v3.R`, `_v3_examples.R`, `_v4.R` and `_v4_examples.R`.
- **Reference judgments:** Claude agents judged every sentence blind (without
  seeing the module's answers), following the written rules in
  `round2/review_instructions_20261115.md`. **These are not human judgments**
  (see "Manual validation" below).
- **Model:** `gpt-oss:20b` in Ollama, on a SURF Research Cloud GPU workspace
  (RTX PRO 6000), at reasoning effort "low", about 1.6 s per sentence.
  - `gpt-oss:120b` and reasoning effort "medium" were tried; neither was
    clearly better.

### Results of version 4

| Sample | Sentences | Right | False alarms | Misses |
|---|---|---|---|---|
| Development batch 1 (used to write the rules) | 360 | 350 | 7 | 3 |
| Development batch 2 (used to write the rules) | 360 | 347 | 7 | 6 |
| Development batch 3 (not seen before) | 360 | 348 (96.7%) | 6 | 6 |
| **Held-out test set** | **3,600** | **3,471 (96.4%, 95% CI 95.8–97.0%)** | **89** | **40** |

On the test set, the reference has 229 misinterpretations:
- 206 nonsig_absence, 17 p_no_evidence and 6 definition errors;
- 43 of the 229 were marked borderline by the reviewers.

The module:
- found 189 of the 229 (83%);
- had 189 of its 278 flags right (68%);
- chose the same category in 177 of the 189 sentences both flagged.

41 of its 129 errors are sentences the reviewers marked borderline. All 18
databases score between 94% and 99%.

**A second blind review of the whole test set**, by Claude Fable 5.2 under the
same rules (`round2/fable_review_test.csv`):

- It agrees with the first review on 3,582 of the 3,600 sentences (99.5%,
  Cohen's kappa 0.96).
- Scored against Fable instead of the first review, the module is right on
  3,481 (96.7%), with 90 false alarms and 29 misses; it finds 87% of the
  misinterpretations, and 68% of its flags are right.
- On the 129 sentences where the module and the first review disagree, Fable
  sides with the first review in 115 and with the module in 14.

The two Claude models apply the rules almost identically. That shows the rules
are applied consistently, not that they are applied as a human coder would.

### What the module does

1. **Finds sentences.** It finds every sentence that reports a *p* value
   (`extract_p_values()`) or a confidence interval (a text pattern), and takes
   that sentence plus the next one.
2. **Labels significance in code.** Each *p* value is labelled significant or
   nonsignificant at .05, and the label is given to the LLM.
3. **Runs two separate LLM checks per sentence:**
   - **Absence check.** A nonsignificant result (or a confidence interval that
     includes the null value) read as showing that an effect is absent or
     effectively zero, or that groups are the same or almost the same:
     `nonsig_absence`, which includes "similar" and "comparable".
     - It is skipped when every *p* value of interest is significant.
     - Before checking the absence wording, it checks a list of words that make
       a claim correct language or out of scope.
   - **Definition check.** What a *p* value or confidence interval means:
     - the nine categories of version 1 (`ci_*`, `p_null_true`,
       `p_due_to_chance`, `p_data_given_null_incomplete`,
       `p_alpha_error_of_result`);
     - `p_no_evidence` ("no evidence" or "not supported" from a nonsignificant
       result; Lakens, 2022);
     - `p_other`.
4. **Gives specific feedback** for `p_no_evidence`, and for absence claims
   worded as "similar" or "comparable".
5. **Adds a note to the report** saying where misses and false alarms are most
   likely.

Correct language that the module does not flag:
- "not significant", "did not differ significantly", "no statistical
  difference", "did not differ reliably";
- "significantly greater for A, but not for B";
- "not found", "not detected", "did not show";
- a claim that an effect is small rather than absent.

### What it does not do, and where it errs

- **It is not perfect:** about 1 in 6 real misinterpretations is missed, and
  about 1 in 3 flags is wrong.
  - It is most likely to **miss** an absence claim that is phrased indirectly
    ("returned to baseline", "remained steady"), that sits in the sentence after
    the statistic, or that follows correct wording ("did not differ
    significantly, so the groups were equal").
  - It **wrongly flags** sentences about assumption or model-fit tests, results
    supported by a Bayes factor, and "but not for" after a significant effect.
    The model often skips its own exclusion list; rewording the prompt reduced
    this but did not stop it.
- **The definition categories are hardly validated.** They are rare: none
  occurred in development batches 1–3, and only 6 in the 3,600 test sentences.
  How well the module finds them is unknown. A sample enriched with likely
  cases (sentences with "probability", "chance", "confident" or "evidence" near
  a *p* value) would be needed.
- **Out of scope by design:**
  - "trend" or "marginally significant" (a separate check covers these);
  - model-fit and heterogeneity tests used to choose a model;
  - absence claims backed by a Bayes factor, an equivalence test, a credible or
    highest-density interval, or a narrow confidence interval;
  - conclusions about effect size or importance;
  - claims about results other than the statistic in the sentence.
- **Text only:** statistics in tables are not checked. *p* values written
  without a decimal point ("p = 1", "p < 1e-10") are not found
  (metacheck issue #642).
- **Validated only for one setup:** `gpt-oss:20b` in Ollama at reasoning effort
  "low". Other models or providers are untested.
- **Many calls in long papers:** each sentence needs one or two model calls.
  - Across the 16,847 papers, a paper has a median of 7 such sentences, and 50
    at the 99th percentile.
  - Metacheck's default `llm_max_calls()` of 30 is too low for some papers.

### Manual validation is still needed

The accuracy figures above compare the module with **Claude's** judgments, not
with human coders. Before the module's validation can be reported, a human
coder should code the test set in **`round2/round2_test_for_coding.xlsx`**:

- **The `to_code` sheet** has all 3,600 test sentences, sorted for coding:
  first the 133 sentences on which the module, the first Claude review and the
  Fable review do not all agree, then the 186 that all three flagged, then the
  rest.
  - Each row shows the statistic (labelled significant or nonsignificant), the
    sentence and the next sentence.
  - It shows the module's verdict, category, quoted claim, explanation and
    feedback.
  - It shows Claude's verdict, category, certainty, quoted claim and reason.
  - It shows Fable's verdict, category, certainty and reason.
- **The yellow columns** `human_misinterpreted`, `human_category` and
  `human_notes` are for the coder. The first two have drop-down lists.
- **The sheets `categories` and `review_rules`** give the category definitions
  and the rules Claude followed.
- At a minimum, code the disagreements, the shared flags and a random sample of
  the remaining sentences; the misses of both the module and Claude can only be
  found in that random sample.
- **Coding tool:** `validation_tool/validation_tool.html` (Chrome or Edge) shows
  one sentence at a time with the module's verdict; the coder clicks "module
  correct", "module wrong", "right flag, wrong category" or "unsure". Claude's
  and Fable's judgments appear only after the verdict. Each coder's codes are
  saved at once to `validation_tool/codes/codes_<name>.csv`; the workbook is not
  changed. The remaining 3,281 sentences are shown in a fixed random order,
  because in the workbook they are sorted by database. See
  `validation_tool/README.txt`.

### Round-2 files

- **`round2_all_databases.R`:** the whole round-2 pipeline, in steps (see the
  header of the script):
  - `find`, `sample` and `split`: the sentences and the samples;
  - `judge dev <batch>` and `judge test final`: the LLM runs;
  - `excel`: the coding workbook;
  - `status`, `start`, `stop`, `setup` and `setup120b`: the SURF workspace,
    through the SURF Research Cloud API and SSH.
  - `ROUND2_MODULE`, `ROUND2_MODEL` and `ROUND2_REASONING` choose the module
    version, model and reasoning effort.
- **Samples:**
  - `round2/round2_dev.csv` and `round2/round2_test.csv` (the samples);
  - `round2/round2_dev_sentences.csv` and `round2/round2_test_sentences.csv`
    (each sentence and the next one, apart).
- **Module runs:** `round2/dev/batch<NN>_<version>[_model][_effort].csv`, one
  file per development batch and module version. `<version>` is the start of
  the module file's MD5 checksum; version 4 is `58b06484`, and its final form
  is `0371f2e5`.
- **Test-set results:**
  - `round2/round2_test_judged.csv` (version 4 on the test set);
  - `round2/reference_test_rules20261115.csv` (the blind Claude reference);
  - `round2/fable_review_test.csv` (the second blind review, by Claude Fable 5.2);
  - `round2/round2_test_for_coding.xlsx` (the coding workbook).
- **References for the development batches:**
  - `round2/dev/reference_batches01-02_rules20261115.csv`;
  - `round2/dev/reference_batch03_rules20261115.csv`;
  - the earlier review files `round2/dev/batch0*_claude_review.csv`.
- `round2/parts/`: the find step's sentence tables per database, and the test
  judgments per database.

## Round 1 (September 2026)

The first validation ran an earlier version of the module on 220
Psychological Science papers and compared it with Claude on a stratified
sample of 435 sentences.

### Files

- **`_p_ci_all_papers_spike_result.rds`** -- the module's raw output from
  running it on 220 papers from the psychsci corpus, via TU/e's SPIKE-1
  gateway (`vllm/best-live`, an OpenAI-compatible endpoint at
  `https://spike-gateway-runai-aiteam.inference.spike.tue.nl/v1`; at run
  time this routed to `deepseek-ai/DeepSeek-V4.1-Flash`). One list entry per
  paper: `traffic_light` (`green`/`red`/`na`/`fail`), a `table` of every
  judged sentence, and a `summary_table`. 56 papers came back `green`, 99
  `red`, 19 `na` (no p-value/CI sentence detected), and 46 `fail` (a SPIKE
  weekly token-budget 429 mid-run, not a real module error).
- **`claude_judgments.csv`** -- Claude's own independent judgment
  (`claude_misinterpreted`, `claude_category`, `claude_notes`) for the same
  435 sentences `build_stratified_435_labeled_xlsx.R` samples, read and
  judged directly rather than via a further scripted LLM call. **A second
  LLM's opinion, not ground truth.**
- **`build_stratified_435_labeled_xlsx.R`** -- the single script that
  reproduces everything: draws a stratified, seeded sample from the raw
  results (150 sentences reporting a significant p value, 150
  nonsignificant, and every CI-only sentence in the corpus -- 135, short of
  a 150 target since that's all the corpus had), retroactively fixes a real
  module bug (below), merges in Claude's judgment, and writes the labeled
  spreadsheet.
  ```
  Rscript build_stratified_435_labeled_xlsx.R
  ```
- **`p_ci_validation_stratified_435_labeled.xlsx`** -- the script's output.
  435 rows, each with the model's judgment (`model_misinterpreted`,
  `model_category`, `model_explanation`, `model_confidence`) alongside
  Claude's (`claude_misinterpreted`, `claude_category`,
  `claude_agrees_with_model`, `claude_notes`). Overall agreement: 384/392
  comparable rows (43 had no model judgment due to extraction failures) =
  98.0%; by stratum: sig 95.8%, nonsig 100%, ci_only 98.1%. Disagreements
  were mostly borderline calls on whether "did not differ significantly"
  crosses from plain reporting into an absence-of-effect claim (the
  `nonsig_sample`/`nonsig_population` categories), plus a few likely model
  false positives and occasional category mismatches.

### A module bug found and fixed here

The SPIKE-hosted model sometimes returned a `misinterpretation_type`
category alongside `misinterpreted == FALSE`, contradicting the module's
own schema description ("if misinterpreted is TRUE, else null").
`ellmer::type_enum()` has no way to enforce a cross-field constraint like
that -- the model can satisfy each field's own type individually while
still violating the relationship prose asked for between them. Found in 4
of 435 sampled rows. Fixed two ways:

1. **In the module itself**: after the LLM call returns,
   `misinterpretation_type` is now forced to `NA` wherever `misinterpreted`
   is `FALSE` or `NA`, for both the structured and prompt-instructed
   fallback code paths.
2. **Retroactively in this repo's data**: `build_stratified_435_labeled_xlsx.R`
   nulls the same stray categories in `_p_ci_all_papers_spike_result.rds`
   (the raw corpus run predates the module fix), so the labeled spreadsheet
   reads as if the fix had always been in place.

### Known limitations of round 1

- SPIKE-1's weekly token budget is a hard cap; a full-corpus run (~1,900
  papers) will very likely need to span more than one week, resuming after
  each reset.
- Claude's judgment is a second-opinion cross-check, not a substitute for
  human-coded validation.
