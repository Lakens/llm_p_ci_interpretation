Validation tool for stat_p_ci_interpretation (round 2 test set)
==============================================================

Files
  validation_tool.html                   the tool: open it in Chrome or Edge
  validation_logic.js, xlsx.full.min.js  needed by the tool; keep them next to validation_tool.html
  codes\                                 created by the tool: one CSV file per coder

The tool reads ..\round2\round2_test_for_coding.xlsx (sheet to_code) and never changes it.

How to use
1. Open validation_tool.html in Chrome or Edge.
2. Click "Open repository folder" and choose the folder llm_p_ci_interpretation (the folder
   above this one). The browser remembers it; next time it opens by itself, or after one click
   on "Reconnect folder".
3. Type your name under "Coder" and press Enter. Each coder gets an own file,
   codes\codes_<name>.csv, so a second coder can work separately.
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
6. After the verdict, the judgments of Claude (first review) and Fable (second review) appear,
   with Claude's quoted claim as a blue line. You can still change your verdict; the CSV keeps
   your first verdict in the column first_verdict.
7. Enter or right arrow: next sentence. Left arrow: previous. U: next sentence not coded.

Order
  Part 1 (133)   the sentences on which the module, Claude and Fable do not all agree
  Part 2 (186)   the sentences all three flagged
  Part 3 (3,281) the sentences none of the three flagged
  Within each part the order is random but fixed (the same for every coder). In the workbook
  part 3 is sorted by database; in the tool it is not, so any number of part-3 sentences coded
  from the start is a random sample across all 18 databases. Code at least parts 1 and 2 and
  the start of part 3.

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
