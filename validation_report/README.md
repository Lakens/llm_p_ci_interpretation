# Validation report of the Metacheck module `stat_p_ci_interpretation`

`report.html` is the report. To make it again from the data, install [Quarto](https://quarto.org) and the R packages `knitr`, `rmarkdown`, `readxl` and `htmltools`, and run in this folder:

```
quarto render report.qmd
```

Every number is calculated from the files in `data/`.

## Files

| File or folder | Content |
|---|---|
| `report.qmd`, `references.bib` | Text of the report and its references |
| `code/analysis.R` | Calculates all results |
| `code/select_columns.R` | Shows how six data files were made from the full model output; not needed for the report |
| `data/codes/` | **The human codes**: `codes_fresh_daniel_lakens.csv` (fresh set) and `codes_daniel_lakens.csv` (test set) |
| `data/round2_fresh_for_coding.xlsx` | The fresh set: 2,520 sentences with the verdicts of versions 5d and 5e and of Claude |
| `data/round2_test_for_coding.xlsx` | The test set: 3,600 sentences with the verdicts of version 4, Claude and Fable |
| `data/recode_*.csv` | Codes that were changed for the analysis because a rule changed |
| `data/prompt_round_sentences.csv` | The test sentences used to compare prompt versions (A = coded, B = flagged by nobody) |
| `data/module_verdicts_prompt_rounds.csv` | Verdicts of versions 4 to 5e on those sentences |
| `data/module_verdicts_nonsig_check.csv` | Answers of versions 5d to 5k in the check of nonsignificant *p* values, on all coded sentences |
| `data/sentences_per_check.csv` | Number of fresh sentences that need this check |
| `data/claude_disagreements.csv` | The cause of each disagreement between the human coder and Claude (grouped by Claude Code) |
| `data/module_verdicts_development.csv`, `data/claude_reference_development.csv` | Verdicts of version 4 and of Claude on development batches 1 to 3 |
| `data/p_ci_validation_stratified_435_labeled.xlsx` | Round 1 |
| `data/sampling_frame.csv` | Papers and sentences per database from which the samples were drawn |
| `data/error_types_5e.csv` | The type of each error of version 5e (grouped by Claude Code) |
| `data/part3_questions.csv` | Sentences in part 3 whose code Claude Code questioned; two were changed afterwards |
| `prompt/` | The module's source code, with the prompt, for each version |
| `review_rules/` | The written rules and categories the LLM reviewers followed |
| `validation_tool/` | The web page used for the coding |

The row numbers (`rowid`) of the fresh set and the test set overlap but refer to different sentences. Never join the codes of one set to the other.

## Looking at the codes in the validation tool

Open `validation_tool/validation_tool.html` in Chrome or Edge, type `daniel lakens` under "Coder", click "Open repository folder", and choose the folder `data`. The tool then shows the sentences with the codes. A click on a verdict changes the file in `data/codes/`, so type another name to try the tool. (`validation_tool/README.txt` describes the folders of the development repository.)

## Adding new codes

Copy the newest `codes_fresh_daniel_lakens.csv` to `data/codes/` and render the report again. The numbers and tables follow the new codes. Read the conclusions again, and add new errors to `data/error_types_5e.csv` and new disagreements with Claude to `data/claude_disagreements.csv` (rendering stops when one is missing).
