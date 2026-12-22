Validation tool for stat_p_ci_interpretation (round 2)
=====================================================

Files
  validation_tool.html                   the tool: open it in Chrome or Edge
  validation_logic.js, xlsx.full.min.js  needed by the tool; keep them next to validation_tool.html
  codes\                                 created by the tool: one CSV file per coder

Two sets of sentences, chosen in the menu "Sentences" at the top:
  Fresh set   ..\round2\round2_fresh_for_coding.xlsx (development batches 4 to 10, 2,520 sentences);
              codes go to codes\codes_fresh_<name>.csv
  Test set    ..\round2\round2_test_for_coding.xlsx (3,600 sentences);
              codes go to codes\codes_<name>.csv
The tool never changes the workbooks. The row numbers (rowid) of the two sets overlap but refer to
different sentences, so never join the codes of one set to the other.

In the fresh set, two versions of the module (5d and 5e) judged every sentence. The tool shows the
verdict of one of them, chosen at random per sentence, without saying which; the other version's
verdict appears after yours, next to Claude's. The columns shown_version and other_version of the
workbook say which was which.

How to use
1. Open validation_tool.html in Chrome or Edge.
2. Click "Open repository folder" and choose the folder llm_p_ci_interpretation (the folder
   above this one). The browser remembers it; next time it opens by itself, or after one click
   on "Reconnect folder".
3. Type your name under "Coder" and press Enter. Each coder gets an own file,
   codes\codes_fresh_<name>.csv (or codes_<name>.csv for the test set), so a second coder can work separately.
4. Each screen shows the statistic (labelled significant or nonsignificant, marked yellow in the
   text), the sentence, the next sentence, and the module's verdict. The claim the module quotes
   has a red line.
5. Choose a verdict on the module (key or button):
     1  Module correct
     2  Module wrong          (module did not flag: choose the category it missed;
                               the list starts on nonsig_absence)
     3  Right flag, wrong category   (only when the module flagged; choose the right category)
     4  Unsure
   Every click is saved at once. Notes are saved when you leave the sentence.
6. After the verdict, the blind judgment of Claude and the other judgment (fresh set: the other
   module version; test set: Fable) appear,
   with Claude's quoted claim as a blue line. You can still change your verdict; the CSV keeps
   your first verdict in the column first_verdict.
7. Enter or right arrow: next sentence. Left arrow: previous. U: next sentence not coded.

Order (numbers of sentences: test set)
  Part 1 (133)   the sentences on which the three judgments do not all agree
  Part 2 (186)   the sentences all three flagged
  Part 3 (509)   the sentences none of the three flagged that report a p value above .05:
                 one the module labelled [nonsignificant], or an unlabelled one such as
                 "p = 1.000" or "p-value = .917"
  Part 4 (2,772) the other sentences none of the three flagged: only significant p values,
                 a confidence interval only, or an unclear value such as "p < .10"
  Within each part the order is random but fixed (the same for every coder), so any number of
  sentences coded from the start of part 3 or part 4 is a random sample of that part, across
  all 18 databases (in the workbook these sentences are sorted by database). Code at least
  parts 1 and 2 and the start of parts 3 and 4.

The CSV (codes\codes_<name>.csv)
  rowid, order_in_tool, part, coding_order (row order in the workbook), database, paper_id,
  stratum, model_misinterpreted, model_category, verdict, first_verdict,
  human_misinterpreted (TRUE / FALSE / empty for unsure), human_category, human_notes, coder,
  saved_at.
  human_misinterpreted and human_category are the values for the yellow columns of the
  workbook; join on rowid.

Notes
- Codes are also kept in the browser. If the folder cannot be written, the status line says so;
  use "Download CSV".
- Safari or Firefox: choose the workbook file by hand and use "Download CSV".
