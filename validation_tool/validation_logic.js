// validation_logic.js — reads a coding workbook (round2/round2_fresh_for_coding.xlsx or
// round2/round2_test_for_coding.xlsx), puts the
// sentences in coding order, turns a verdict on the module into human codes, and writes/reads the
// coder's CSV. Used by validation_tool.html; also loadable in Node for testing.
(function (root) {
  "use strict";

  // The two sets of sentences. Their rowids overlap (both run from 1 to 3,600), so each set has
  // its own code file. The seed gives the same order for every coder.
  // In the fresh set the third judgment is the other version of the module instead of Fable's review.
  var SETS = {
    fresh: { label: "Fresh set (batches 4-10)", book: "round2_fresh_for_coding.xlsx", seed: "p_ci_round2_fresh", prefix: "codes_fresh_" },
    test:  { label: "Test set (parts 1 and 2 coded in December)", book: "round2_test_for_coding.xlsx", seed: "p_ci_round2_test", prefix: "codes_" }
  };
  var PARTS = [
    { key: "part1", label: "Part 1" },   // the three judgments do not all agree (test set: 133)
    { key: "part2", label: "Part 2" },   // all three flagged (test set: 186)
    { key: "part3", label: "Part 3" },   // none of the three flagged, with a p value above .05 (test set: 509)
    { key: "part4", label: "Part 4" }    // none of the three flagged, the rest (test set: 2,772): only significant p values, CI only, unclear
  ];

  // Does the sentence report a p value above .05? Either a p value the module labelled
  // "[nonsignificant]", or an unlabelled one written as "p = 0.82", "p > .1", "p-value = .917".
  function hasNonsigP(statistic) {
    return String(statistic || "").split(/;\s*/).some(function (s) {
      if (/\[nonsignificant\]/i.test(s)) return true;
      if (/\[significant\]/i.test(s)) return false;
      var m = /\bp(?:[\s-]*values?)?\s*(=|>|\u2265|>=)\s*(\d*\.?\d+)/i.exec(s);
      return !!m && Number(m[2]) > 0.05 && Number(m[2]) <= 1;
    });
  }

  // Random order that is the same every time (seeded by text).
  function seededShuffle(list, seedText) {
    var h = 2166136261;
    for (var i = 0; i < seedText.length; i++) { h ^= seedText.charCodeAt(i); h = Math.imul(h, 16777619); }
    var s = h >>> 0;
    function rand() { s = (s + 0x6D2B79F5) >>> 0; var t = s; t = Math.imul(t ^ (t >>> 15), t | 1);
      t ^= t + Math.imul(t ^ (t >>> 7), t | 61); return ((t ^ (t >>> 14)) >>> 0) / 4294967296; }
    var a = list.slice();
    for (var j = a.length - 1; j > 0; j--) { var k = Math.floor(rand() * (j + 1)); var tmp = a[j]; a[j] = a[k]; a[k] = tmp; }
    return a;
  }

  function rows(wb, name) {
    var ws = wb.Sheets[name];
    if (!ws) return [];
    return root.XLSX.utils.sheet_to_json(ws, { defval: "" });
  }

  // TRUE / FALSE / "" from a workbook cell (Excel gives booleans; text "TRUE" is accepted too)
  function bool(v) {
    if (v === true || v === false) return v;
    var s = String(v).trim().toUpperCase();
    return s === "TRUE" ? true : s === "FALSE" ? false : null;
  }
  function txt(v) { return v === null || v === undefined ? "" : String(v); }

  function buildData(wb) {
    var raw = rows(wb, "to_code");
    if (!raw.length) throw new Error("the workbook has no sheet 'to_code' (or it is empty)");
    var categories = rows(wb, "lists").map(function (r) { return txt(r.category).trim(); }).filter(Boolean);

    var set = "other_misinterpreted" in raw[0] ? "fresh" : "test", third = set === "fresh" ? "other_" : "fable_";

    var items = raw.map(function (r) {
      var m = bool(r.model_misinterpreted), c = bool(r.claude_misinterpreted), f = bool(r[third + "misinterpreted"]);
      var part = (m === true && c === true && f === true) ? "part2" : (m === c && c === f) ? (hasNonsigP(r.statistic) ? "part3" : "part4") : "part1";
      return {
        rowid: txt(r.rowid), coding_order: txt(r.coding_order), part: part,
        database: txt(r.database), paper_id: txt(r.paper_id), stratum: txt(r.stratum),
        statistic: txt(r.statistic), sentence: txt(r.sentence), next_sentence: txt(r.next_sentence),
        model: { misinterpreted: m, category: txt(r.model_category), quoted_claim: txt(r.model_quoted_claim),
                 explanation: txt(r.model_explanation), feedback: txt(r.model_feedback) },
        claude: { misinterpreted: c, category: txt(r.claude_category), certainty: txt(r.claude_certainty),
                  quoted_claim: txt(r.claude_quoted_claim), why: txt(r.claude_why) },
        third: { label: set === "fresh" ? "Other module version (" + txt(r.other_version) + ")" : "Fable (second review)",
                 misinterpreted: f, category: txt(r[third + "category"]), certainty: txt(r[third + "certainty"]), why: txt(r[third + "why"]) }
      };
    });

    // Parts in order; within each part a fixed random order (part 3 is sorted by database in the workbook)
    var ordered = [];
    PARTS.forEach(function (p) {
      ordered = ordered.concat(seededShuffle(items.filter(function (it) { return it.part === p.key; }), SETS[set].seed + ":" + p.key));
    });
    ordered.forEach(function (it, i) { it.order = i + 1; });
    return { set: set, items: ordered, categories: categories, parts: PARTS };
  }

  // ---- verdicts ------------------------------------------------------------------
  // module_correct, module_wrong, wrong_category, unsure
  var VERDICTS = {
    module_correct: "Module correct",
    module_wrong: "Module wrong",
    wrong_category: "Right flag, wrong category",
    unsure: "Unsure"
  };

  function verdictAllowed(item, verdict) {
    if (!VERDICTS[verdict]) return false;
    if (verdict === "wrong_category") return item.model.misinterpreted === true;
    return true;
  }

  // Does this verdict need a category from the coder? (module missed one, or chose the wrong category)
  function needsCategory(item, verdict) {
    return (verdict === "module_wrong" && item.model.misinterpreted === false) || verdict === "wrong_category";
  }

  // The category list offered when one is needed, and the value it starts on
  function categoryChoices(item, verdict, categories) {
    if (verdict === "wrong_category") return categories.filter(function (c) { return c !== item.model.category; });
    return categories;
  }
  function defaultCategory(item, verdict) {
    return (verdict === "module_wrong" && item.model.misinterpreted === false) ? "nonsig_absence" : "";
  }

  // -> { human_misinterpreted: "TRUE"|"FALSE"|"", human_category: "...", complete: bool }
  function humanCodes(item, code) {
    var v = code && code.verdict, m = item.model.misinterpreted;
    if (!v) return { human_misinterpreted: "", human_category: "", complete: false };
    if (v === "unsure") return { human_misinterpreted: "", human_category: "", complete: true };
    if (v === "module_correct") return { human_misinterpreted: m ? "TRUE" : "FALSE", human_category: m ? item.model.category : "", complete: true };
    if (v === "module_wrong" && m) return { human_misinterpreted: "FALSE", human_category: "", complete: true };
    var cat = code.category || "";
    return { human_misinterpreted: "TRUE", human_category: cat, complete: cat !== "" };
  }

  // ---- highlighting --------------------------------------------------------------
  // Dashes and curly quotes count as their plain forms (the model often writes U+2011 where the paper has "-")
  function norm(ch) {
    return ch.replace(/[\u2010-\u2015\u2212]/g, "-").replace(/[\u2018\u2019]/g, "'").replace(/[\u201C\u201D]/g, '"').toLowerCase();
  }

  // Find needle in text, ignoring case and all white space; returns [[start, end), ...] in text positions.
  function findRanges(text, needle) {
    text = String(text || "");
    var out = [], map = [], stripped = "";
    for (var i = 0; i < text.length; i++) if (!/\s/.test(text[i])) { map.push(i); stripped += norm(text[i]); }
    var n = norm(String(needle || "").replace(/\s+/g, ""));
    if (n.length < 2) return out;
    var from = 0, at;
    while ((at = stripped.indexOf(n, from)) !== -1) {
      out.push([map[at], map[at + n.length - 1] + 1]);
      from = at + n.length;
    }
    return out;
  }

  // "p = 0.40 [nonsignificant]; 95% CI" -> ["p = 0.40", "95% CI"]
  function statisticParts(statistic) {
    return String(statistic || "").split(/;\s*/).map(function (s) {
      return s.replace(/\s*\[(non)?significant\]\s*$/i, "").trim();
    }).filter(Boolean);
  }

  // A quoted claim as needles: the whole claim if it occurs in the texts; otherwise its pieces
  // (the model joins parts with "..." or commas), each at least 8 characters long.
  function claimNeedles(claim, texts) {
    claim = String(claim || "").trim();
    if (!claim) return [];
    var found = texts.some(function (t) { return findRanges(t, claim).length; });
    if (found) return [claim];
    return claim.split(/\s*(?:\.\.\.|\u2026|[,;])\s*/).filter(function (p) { return p.replace(/\s+/g, "").length >= 8; });
  }

  function esc(s) { return String(s == null ? "" : s).replace(/[&<>"]/g, function (c) { return { "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" }[c]; }); }

  // marks: [{ needles: [...], cls: "stat" }, ...] -> HTML with <mark class="..."> around every match (overlaps allowed)
  function highlight(text, marks) {
    text = String(text || "");
    var classes = new Array(text.length);
    for (var i = 0; i < text.length; i++) classes[i] = [];
    marks.forEach(function (mk) {
      mk.needles.forEach(function (nd) {
        findRanges(text, nd).forEach(function (r) {
          for (var k = r[0]; k < r[1]; k++) if (classes[k].indexOf(mk.cls) < 0) classes[k].push(mk.cls);
        });
      });
    });
    var html = "", cur = "", run = "";
    function flush() { if (!run) return; html += cur ? '<mark class="' + cur + '">' + esc(run) + "</mark>" : esc(run); run = ""; }
    for (var j = 0; j < text.length; j++) {
      var c = classes[j].slice().sort().join(" ");
      if (c !== cur) { flush(); cur = c; }
      run += text[j];
    }
    flush();
    return html;
  }

  // ---- CSV -----------------------------------------------------------------------
  var CSV_COLS = ["rowid", "order_in_tool", "part", "coding_order", "database", "paper_id", "stratum",
                  "model_misinterpreted", "model_category", "verdict", "first_verdict",
                  "human_misinterpreted", "human_category", "human_notes", "coder", "saved_at"];

  function csvCell(v) {
    var s = v === undefined || v === null ? "" : String(v);
    return /[",\r\n;]/.test(s) ? '"' + s.replace(/"/g, '""') + '"' : s;
  }
  function tf(b) { return b === true ? "TRUE" : b === false ? "FALSE" : ""; }

  // Every coded sentence, in tool order. codes: { rowid: {verdict, first_verdict, category, notes, saved_at} }
  function codesToCsv(coder, items, codes) {
    var lines = [CSV_COLS.join(",")];
    items.forEach(function (it) {
      var c = codes[it.rowid];
      if (!c || !c.verdict) return;
      var h = humanCodes(it, c);
      lines.push([it.rowid, it.order, it.part, it.coding_order, it.database, it.paper_id, it.stratum,
                  tf(it.model.misinterpreted), it.model.category, c.verdict, c.first_verdict || c.verdict,
                  h.human_misinterpreted, h.human_category, c.notes || "", coder, c.saved_at || ""].map(csvCell).join(","));
    });
    return "\uFEFF" + lines.join("\r\n") + "\r\n";
  }

  // Read back a CSV written by codesToCsv -> { rowid: {verdict, first_verdict, category, notes, saved_at} }
  function csvToCodes(text) {
    var wb = root.XLSX.read(String(text).replace(/^\uFEFF/, ""), { type: "string", raw: true });
    var out = {};
    root.XLSX.utils.sheet_to_json(wb.Sheets[wb.SheetNames[0]], { defval: "", raw: true }).forEach(function (r) {
      var id = txt(r.rowid).trim(), v = txt(r.verdict).trim();
      if (!id || !VERDICTS[v]) return;
      var needCat = v === "wrong_category" || (v === "module_wrong" && txt(r.model_misinterpreted).toUpperCase() === "FALSE");
      out[id] = { verdict: v, first_verdict: txt(r.first_verdict).trim() || v,
                  category: needCat ? txt(r.human_category) : "", notes: txt(r.human_notes), saved_at: txt(r.saved_at) };
    });
    return out;
  }

  // Combine two sets of codes; per sentence the one saved last wins
  function mergeCodes(a, b) {
    var out = {};
    [a || {}, b || {}].forEach(function (set) {
      Object.keys(set).forEach(function (id) {
        if (!out[id] || String(set[id].saved_at || "") >= String(out[id].saved_at || "")) out[id] = set[id];
      });
    });
    return out;
  }

  function csvName(coder, set) {
    return SETS[set || "test"].prefix + String(coder).trim().replace(/[^A-Za-z0-9]+/g, "_").replace(/^_|_$/g, "") + ".csv";
  }

  var api = { SETS: SETS, buildData: buildData, hasNonsigP: hasNonsigP, seededShuffle: seededShuffle, VERDICTS: VERDICTS, verdictAllowed: verdictAllowed,
              needsCategory: needsCategory, categoryChoices: categoryChoices, defaultCategory: defaultCategory,
              humanCodes: humanCodes, findRanges: findRanges, statisticParts: statisticParts, claimNeedles: claimNeedles, highlight: highlight,
              esc: esc, codesToCsv: codesToCsv, csvToCodes: csvToCodes, mergeCodes: mergeCodes, csvName: csvName };
  if (typeof module !== "undefined" && module.exports) module.exports = api; else root.PciValidation = api;
})(typeof window !== "undefined" ? window : globalThis);
