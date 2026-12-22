# ─────────────────────────────────────────────────────────────────────────────
# Round 2 validation of stat_p_ci_interpretation: a larger sample across fields.
#
# Round 1 (build_stratified_435_labeled_xlsx.R) used 220 Psychological Science
# papers. Round 2 draws from 18 paper databases (the scienceverse/papers
# corpora) two separate sets of 3,600 sentences each, 100 papers per database
# and 2 sentences per paper, with no paper in both:
#
#   development set -- for improving the module, in 10 batches of 360 (10
#                      papers per database in each batch). Each new version
#                      of the module is tried on a batch it has not seen.
#   test set        -- for the final test only, once the module is settled.
#                      Do not look at it, or judge it, before then.
#
# Steps:
#   1. find   -- for every paper in every database, find each sentence that
#                reports a p value or confidence interval, with the module's
#                own code (stat_p_ci_interpretation() with the LLM off). No LLM
#                is used. One file per database in round2/parts/sentences/.
#   2. sample -- per database, among papers with at least 2 such sentences,
#                draw 100 papers for the test set and then 100 other papers
#                for the development set, and 2 sentences at random per paper.
#                Psych Science papers used in round 1 are left out. Writes
#                round2/round2_test.csv and round2/round2_dev.csv.
#   3. judge  -- send sentences to the LLM with the module's own judging step
#                (.p_ci_llm_judge()). The lasting LLM cache keeps every answer,
#                so a stopped run resumes where it stopped. The model's
#                reasoning is saved with each judgment (column .reasoning).
#                A sentence without a judgment after the first pass (the
#                module's own settings: temperature 0, seed 8675309) is asked
#                again up to 3 times at temperature 1 with seeds 8675310 to
#                8675312; column `attempt` says which pass gave the judgment.
#                gpt-oss in Ollama sometimes keeps writing inside the JSON
#                answer's explanation until its length limit, and for some
#                sentences it does so every time at temperature 0 (found on 14
#                November 2026: 10 of 10 repeats for one sentence, 0 of 10 for
#                five others; at temperature 1 that sentence finished 5 of 5).
#                  judge dev <batch>  -- one development batch (1 to 10).
#                    Writes round2/dev/batch<NN>_<version>.csv, where
#                    <version> is the first 8 characters of the module file's
#                    MD5 checksum, so results of each module version are kept
#                    apart and an earlier batch can be judged again by a later
#                    version.
#                  judge dev <batch> trial -- the first 2 sentences of each
#                    database in that batch (36 in all), to time the model;
#                    saves nothing but the LLM cache.
#                  judge test final -- the test set, one file per database in
#                    round2/parts/judged/, then round2/round2_test_judged.csv.
#
# Steps 1, 2 and the test judging skip work whose file already exists, so a
# stopped run can be restarted with the same command. Add "redo"
# (Rscript round2_all_databases.R find redo) to rewrite the find step's files,
# e.g. after the module's sentence finding changed.
#
# Databases: the 17 corpus releases other than psychsci and psychsci_oa, plus
# the full local Psychological Science set (1,937 papers). The psychsci and
# psychsci_oa releases are left out because every paper in them is also in
# the full local set.
#
# Model: gpt-oss:20b in Ollama on the SURF GPU workspace `metacheckgpu`
# (RTX PRO 6000, 96 GB), as the variant gpt-oss:20b-capped, whose answers stop
# at 2,000 tokens. The cap is set in the model itself because Ollama's
# OpenAI-compatible address ignores the max_completion_tokens that metacheck
# sends, so a runaway answer would otherwise go on for over 13,000 tokens. The
# judge step opens an SSH tunnel from localhost:11435 to the workspace's
# Ollama by itself when no Ollama with the model answers there (11435, since a
# local Ollama may already use 11434). Another model or workspace: set
# ROUND2_MODEL or ROUND2_HOST ("vllm/..." models use TU/e SPIKE).
#
#   0. setup  -- installs Ollama on the workspace over SSH (context 16,384
#                tokens, model kept loaded, listening on 127.0.0.1 only),
#                downloads gpt-oss:20b and creates gpt-oss:20b-capped. Safe
#                to run again.
#
# ── HOW TO USE ───────────────────────────────────────────────────────────────
#   Rscript round2_all_databases.R setup
#   Rscript round2_all_databases.R find
#   Rscript round2_all_databases.R sample
#   Rscript round2_all_databases.R judge dev 1 trial
#   Rscript round2_all_databases.R judge dev 1
#   Rscript round2_all_databases.R judge test final
# ─────────────────────────────────────────────────────────────────────────────

args <- commandArgs(trailingOnly = TRUE)
step <- args[1]
redo <- "redo" %in% args # rewrite this step's files instead of skipping them
if (is.na(step) || !step %in% c("status", "start", "stop", "setup", "setup120b", "setup20b", "find", "sample", "split", "judge", "excel")) {
  stop("Give one step: status, start, stop, setup, setup120b, setup20b, find, sample, split, judge or excel", call. = FALSE)
}

# ── status, start, stop: the SURF GPU workspace ──────────────────────────────
# Through the SURF Research Cloud API (workspace server, documented at
# https://gw.live.surfresearchcloud.nl/v1/workspace/swagger/docs/). A paused
# workspace keeps its disk (Ollama and the models stay installed) and uses no
# GPU credits. Needs a personal API token from the SRC portal (Profile > API
# tokens) as SRC_API_KEY in the .Renviron below; it is never printed.
if (step %in% c("status", "start", "stop")) {
  readRenviron("C:/Users/dlakens/OneDrive - TU Eindhoven/Documents/.Renviron")
  token <- Sys.getenv("SRC_API_KEY", Sys.getenv("SRC_API_TOKEN"))
  if (!nzchar(token)) stop("Add SRC_API_KEY to the .Renviron first", call. = FALSE)
  ws_id <- Sys.getenv("ROUND2_WORKSPACE_ID", "67841a5c-1f17-4e6a-820f-46a4be7ce85c")
  ws_url <- paste0("https://gw.live.surfresearchcloud.nl/v1/workspace/workspaces/", ws_id, "/")
  src_req <- function(url) {
    httr2::request(url) |>
      httr2::req_headers(authorization = token, accept = "application/json", .redact = "authorization") |>
      httr2::req_timeout(60) |>
      httr2::req_error(is_error = function(resp) FALSE)
  }
  ws_status <- function() {
    resp <- httr2::req_perform(src_req(ws_url))
    if (httr2::resp_status(resp) != 200) {
      stop("SRC API answered ", httr2::resp_status(resp), ": ",
           httr2::resp_body_string(resp), call. = FALSE)
    }
    httr2::resp_body_json(resp)$status
  }
  status <- ws_status()
  message("Workspace ", ws_id, ": ", status)
  if (step == "status") {
    # remaining budgets of the wallets (SURF books use per day, a day late)
    resp <- httr2::req_perform(src_req("https://gw.live.surfresearchcloud.nl/v1/wallet/wallets/"))
    if (httr2::resp_status(resp) == 200) {
      for (w in httr2::resp_body_json(resp)) {
        for (b in w$budgets) {
          message(sprintf("%s, %s: %s of %s %s remaining (valid to %s)", w$name,
                          paste(unlist(b$products), collapse = "+"),
                          format(signif(as.numeric(b$budget_remaining %||% NA), 4), big.mark = ","),
                          format(as.numeric(b$actual_budget %||% NA), big.mark = ","),
                          b$accounting_unit %||% "", b$valid_to %||% "?"))
        }
      }
    }
  }
  if (step != "status") {
    action <- if (step == "start") "resume" else "pause"
    target <- if (step == "start") "running" else "paused"
    if (identical(status, target)) {
      message("Already ", target)
    } else {
      resp <- src_req(paste0(ws_url, "actions/", action, "/")) |>
        httr2::req_body_json(setNames(list(), character(0))) |>
        httr2::req_perform()
      if (httr2::resp_status(resp) >= 300) {
        stop("The ", action, " request was refused (", httr2::resp_status(resp), "): ",
             httr2::resp_body_string(resp), call. = FALSE)
      }
      message("Asked SURF to ", action, "; waiting until the workspace is ", target)
      for (i in 1:120) { # up to 30 minutes
        Sys.sleep(15)
        status <- ws_status()
        if (identical(status, target) || status %in% c("failed", "unhealthy")) break
      }
      message("Workspace: ", status)
      if (step == "start" && identical(status, "running")) {
        # the machine can be "running" before it accepts logins
        for (i in 1:40) {
          ok <- suppressWarnings(system2("ssh", c("-i", "C:/Users/dlakens/.ssh/id_ed25519_surf",
            "-o", "BatchMode=yes", "-o", "ConnectTimeout=10",
            "-o", "UserKnownHostsFile=C:/Users/dlakens/.ssh/known_hosts_metacheckgpu",
            paste0("dlakens@", Sys.getenv("ROUND2_HOST", "metacheckgpu.metacheck.src.surf-hosted.nl")),
            "systemctl is-active ollama"), stdout = TRUE, stderr = TRUE))
          if (any(ok == "active")) break
          Sys.sleep(15)
        }
        message(if (any(ok == "active")) "Logins work and Ollama is running" else
          "The workspace runs, but logins or Ollama did not answer yet")
      }
    }
  }
  quit(save = "no")
}

# the SURF GPU workspace and how to reach it
gpu_host <- Sys.getenv("ROUND2_HOST", "metacheckgpu.metacheck.src.surf-hosted.nl")
ssh_key  <- "C:/Users/dlakens/.ssh/id_ed25519_surf"
ssh_args <- c("-i", ssh_key, "-o", "BatchMode=yes",
              "-o", "UserKnownHostsFile=C:/Users/dlakens/.ssh/known_hosts_metacheckgpu",
              "-o", "StrictHostKeyChecking=accept-new")
# runs a shell script on the workspace, sent on standard input so no quoting
# is needed; written with Unix line endings, since a Windows "\r" at the end
# of each line breaks the commands
ssh_run <- function(script) {
  f <- tempfile(fileext = ".sh")
  con <- file(f, "wb")
  writeLines(strsplit(script, "\n")[[1]], con, sep = "\n")
  close(con)
  on.exit(unlink(f))
  out <- system2("ssh", c(ssh_args, paste0("dlakens@", gpu_host), "bash -s"),
                 stdin = f, stdout = TRUE, stderr = TRUE)
  if (!is.null(attr(out, "status"))) stop(paste(out, collapse = "\n"), call. = FALSE)
  out
}

# ── 0: setup ─────────────────────────────────────────────────────────────────
if (step == "setup") {
  out <- ssh_run(paste(
    "set -e",
    "command -v ollama >/dev/null || curl -fsSL https://ollama.com/install.sh | sh >/tmp/ollama-install.log 2>&1",
    "sudo mkdir -p /etc/systemd/system/ollama.service.d",
    "printf '[Service]\\nEnvironment=OLLAMA_CONTEXT_LENGTH=16384\\nEnvironment=OLLAMA_KEEP_ALIVE=-1\\nEnvironment=OLLAMA_HOST=127.0.0.1:11434\\n' | sudo tee /etc/systemd/system/ollama.service.d/override.conf >/dev/null",
    "sudo systemctl daemon-reload && sudo systemctl restart ollama && sleep 3",
    "ollama pull gpt-oss:20b >/dev/null 2>&1",
    "printf 'FROM gpt-oss:20b\\nPARAMETER num_predict 2000\\n' > /tmp/Modelfile",
    "ollama create gpt-oss:20b-capped -f /tmp/Modelfile >/dev/null 2>&1",
    "nvidia-smi --query-gpu=name,memory.total --format=csv,noheader",
    "ollama --version",
    "ollama list",
    sep = "\n"))
  message(paste(out, collapse = "\n"))
  quit(save = "no")
}

# ── 0b: setup120b ────────────────────────────────────────────────────────────
# gpt-oss:120b (about 65 GB) does not fit safely on the boot disk (66 GB free
# on 14 Nov 2026, and a full boot disk cannot be recovered), so it runs in a
# second Ollama that keeps its models on the temporary disk /mnt/scratch
# (2.8 TB; possibly wiped when the workspace restarts, then run this again)
# and listens on 127.0.0.1:11500. The first Ollama (port 11434, gpt-oss:20b)
# is not touched. Judge with it: ROUND2_MODEL=ollama/gpt-oss:120b-capped
# ROUND2_REMOTE_PORT=11500.
if (step == "setup120b") {
  out <- ssh_run(paste(
    "set -e",
    "sudo mkdir -p /mnt/scratch/ollama-120b && sudo chown $(whoami) /mnt/scratch/ollama-120b",
    "export OLLAMA_HOST=127.0.0.1:11500 OLLAMA_MODELS=/mnt/scratch/ollama-120b",
    "if ! curl -s http://127.0.0.1:11500/api/version >/dev/null; then",
    "  OLLAMA_CONTEXT_LENGTH=16384 OLLAMA_KEEP_ALIVE=-1 nohup ollama serve >/mnt/scratch/ollama-120b/serve.log 2>&1 &",
    "  sleep 5",
    "fi",
    "ollama pull gpt-oss:120b >/dev/null 2>&1",
    "printf 'FROM gpt-oss:120b\\nPARAMETER num_predict 2000\\n' > /mnt/scratch/ollama-120b/Modelfile",
    "ollama create gpt-oss:120b-capped -f /mnt/scratch/ollama-120b/Modelfile >/dev/null 2>&1",
    "ollama list",
    "df -h / /mnt/scratch | tail -2",
    sep = "\n"))
  message(paste(out, collapse = "\n"))
  quit(save = "no")
}

# ── 0c: setup20b ─────────────────────────────────────────────────────────────
# Since 12 December 2026 the workspace's own Ollama (port 11434) holds only
# gpt-oss:120b, with 15 GB left on the boot disk, too little to add
# gpt-oss:20b safely. This starts a second Ollama for gpt-oss:20b-capped
# that keeps its models on /mnt/scratch (wiped when the workspace restarts;
# then run this again) and listens on 127.0.0.1:11500, with the context of
# 16,384 tokens the November runs had. The workspace's own Ollama is not
# touched. Judge with it: ROUND2_REMOTE_PORT=11500. Stop it afterwards with
# "pkill -f 'ollama serve' -u $(whoami)" on the workspace, or a restart.
if (step == "setup20b") {
  out <- ssh_run(paste(
    "set -e",
    "sudo mkdir -p /mnt/scratch/ollama-20b && sudo chown $(whoami) /mnt/scratch/ollama-20b",
    "export OLLAMA_HOST=127.0.0.1:11500 OLLAMA_MODELS=/mnt/scratch/ollama-20b",
    "if ! curl -s http://127.0.0.1:11500/api/version >/dev/null; then",
    "  OLLAMA_CONTEXT_LENGTH=16384 OLLAMA_KEEP_ALIVE=-1 setsid nohup ollama serve >/mnt/scratch/ollama-20b/serve.log 2>&1 < /dev/null &",
    "  sleep 5",
    "fi",
    "ollama pull gpt-oss:20b >/dev/null 2>&1",
    "printf 'FROM gpt-oss:20b\\nPARAMETER num_predict 2000\\n' > /mnt/scratch/ollama-20b/Modelfile",
    "ollama create gpt-oss:20b-capped -f /mnt/scratch/ollama-20b/Modelfile >/dev/null 2>&1",
    "ollama --version",
    "ollama list",
    "df -h / /mnt/scratch | tail -2",
    sep = "\n"))
  message(paste(out, collapse = "\n"))
  quit(save = "no")
}

metacheck_path <- "../metacheck-new"
psychsci_path  <- "../papers/psychsci/psychsci.rds"
round1_path    <- "_p_ci_all_papers_spike_result.rds"
# ROUND2_MODULE chooses another module version, e.g.
# stat_p_ci_interpretation_v2.R (two separate checks)
module_path    <- Sys.getenv("ROUND2_MODULE", "stat_p_ci_interpretation.R")
out_dir        <- "round2"
sentence_dir   <- file.path(out_dir, "parts", "sentences")
judged_dir     <- file.path(out_dir, "parts", "judged")
dev_dir        <- file.path(out_dir, "dev")
test_path      <- file.path(out_dir, "round2_test.csv")
dev_path       <- file.path(out_dir, "round2_dev.csv")
# the sentence with the statistic and the sentence after it, separately, for
# module versions that judge them apart (step split)
dev_split_path <- file.path(out_dir, "round2_dev_sentences.csv")
test_split_path <- file.path(out_dir, "round2_test_sentences.csv")
test_judged_path <- file.path(out_dir, "round2_test_judged.csv")

N_PAPERS    <- 100 # per database, in each of the two sets
N_SENTENCES <- 2   # per paper
N_BATCHES   <- 10  # development batches
SEED        <- 20261114

databases <- c("bmcmed", "bmcoral", "collabra", "ece3", "elife", "frontiers",
               "ijos", "iperc", "jdm", "joc", "jssm", "natcomm", "openmind",
               "plosbio", "plosmed", "plosone", "psychsci", "scan")

for (d in c(sentence_dir, judged_dir, dev_dir)) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}

suppressMessages(devtools::load_all(metacheck_path, quiet = TRUE))
mod <- new.env(parent = asNamespace("metacheck"))
sys.source(module_path, envir = mod)

load_database <- function(db) {
  if (db == "psychsci") return(readRDS(psychsci_path))
  papers_load(db, cache = TRUE)
}

# ── 1: find ──────────────────────────────────────────────────────────────────
if (step == "find") {
  llm_use(FALSE)
  for (db in databases) {
    f <- file.path(sentence_dir, paste0(db, ".rds"))
    if (file.exists(f) && !redo) {
      message(db, ": already done")
      next
    }
    t0 <- Sys.time()
    papers <- load_database(db)
    res <- mod$stat_p_ci_interpretation(papers)
    tab <- res$table
    tab$database <- rep(db, nrow(tab))
    saveRDS(list(table = tab, n_papers = length(papers)), f)
    message(sprintf("%s: %d papers, %d sentences, %d papers with 2 or more (%.1f min)",
                    db, length(papers), nrow(tab),
                    sum(table(tab$paper_id) >= N_SENTENCES),
                    as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  }
}

# ── 2: sample ────────────────────────────────────────────────────────────────
if (step == "sample") {
  if ((file.exists(test_path) || file.exists(dev_path)) && !redo) {
    stop("The sets already exist; add redo to draw them again", call. = FALSE)
  }
  round1_ids <- names(readRDS(round1_path))

  # 2 random sentences from each chosen paper
  draw_sentences <- function(tab, ids) {
    rows <- unlist(lapply(ids, function(id) {
      idx <- which(tab$paper_id == id)
      idx[sample.int(length(idx), N_SENTENCES)]
    }))
    tab[rows, , drop = FALSE]
  }

  test_parts <- list()
  dev_parts <- list()
  for (i in seq_along(databases)) {
    db <- databases[i]
    tab <- readRDS(file.path(sentence_dir, paste0(db, ".rds")))$table
    if (db == "psychsci") tab <- tab[!tab$paper_id %in% round1_ids, , drop = FALSE]
    counts <- table(tab$paper_id)
    eligible <- sort(names(counts)[counts >= N_SENTENCES])
    if (length(eligible) < 2 * N_PAPERS) {
      stop(db, " has only ", length(eligible), " eligible papers", call. = FALSE)
    }

    # test set
    set.seed(SEED + i)
    test_ids <- sample(eligible, N_PAPERS)
    test_parts[[db]] <- draw_sentences(tab, test_ids)

    # development set: other papers only, each paper in one batch
    set.seed(SEED + 1000 + i)
    dev_ids <- sample(setdiff(eligible, test_ids), N_PAPERS)
    dev <- draw_sentences(tab, dev_ids)
    batch_of <- setNames(sample(rep(seq_len(N_BATCHES), length.out = N_PAPERS)), dev_ids)
    dev$batch <- unname(batch_of[dev$paper_id])
    dev_parts[[db]] <- dev
    message(sprintf("%s: %d eligible papers, %d test and %d development papers drawn",
                    db, length(eligible), length(test_ids), length(dev_ids)))
  }

  tidy <- function(smp) {
    is_sig <- !is.na(smp$p_value) & smp$p_value <= 0.05 &
      !is.na(smp$p_comp) & smp$p_comp %in% c("<", "=")
    smp$stratum <- ifelse(is.na(smp$p_value), "ci_only", ifelse(is_sig, "sig", "nonsig"))
    smp$rowid <- seq_len(nrow(smp))
    keep <- c("rowid", "batch", "database", "paper_id", "stratum", "stat_type",
              "stat_text", "p_comp", "p_value", "section_id", "paragraph_id",
              "text_id", "expanded")
    smp[, intersect(keep, names(smp))]
  }
  test <- tidy(dplyr::bind_rows(test_parts))
  dev <- tidy(dplyr::bind_rows(dev_parts))
  dev <- dev[order(dev$batch, dev$database, dev$rowid), ]
  dev$rowid <- seq_len(nrow(dev))
  stopifnot(length(intersect(test$paper_id, dev$paper_id)) == 0)
  write.csv(test, test_path, row.names = FALSE)
  write.csv(dev, dev_path, row.names = FALSE)
  message("\nTest set: ", nrow(test), " sentences (", test_path, ")")
  message("Development set: ", nrow(dev), " sentences (", dev_path, ")")
  print(table(batch = dev$batch, dev$stratum))
}

# ── 2b: split ────────────────────────────────────────────────────────────────
# For every development sentence, the sentence that reports the statistic on
# its own, found as the module finds it (expand_text with plus = 0), and the
# rest of `expanded` as the next sentence. Module version 2 marks the two
# apart in its input. Writes round2/round2_dev_sentences.csv (rowid,
# sentence, next_sentence).
# "split test" does the same for the test set (round2/round2_test_sentences.csv).
if (step == "split") {
  if ("test" %in% args) {
    dev_path <- test_path
    dev_split_path <- test_split_path
  }
  if (file.exists(dev_split_path) && !redo) {
    stop("The file already exists; add redo to make it again", call. = FALSE)
  }
  dev <- read.csv(dev_path, stringsAsFactors = FALSE)
  parts <- list()
  for (db in databases) {
    rows <- dev[dev$database == db, , drop = FALSE]
    papers <- load_database(db)
    papers <- papers[intersect(names(papers), unique(rows$paper_id))]
    one <- expand_text(rows[, c("rowid", "paper_id", "section_id", "paragraph_id", "text_id")],
                       papers, expand_to = "sentence", plus = 0)
    parts[[db]] <- data.frame(rowid = one$rowid, sentence = one$expanded)
    message(db, ": ", nrow(one), " sentences")
  }
  s <- dplyr::bind_rows(parts)
  s <- merge(dev[, c("rowid", "expanded")], s, by = "rowid", all.x = TRUE)
  ok <- !is.na(s$sentence) & startsWith(s$expanded, s$sentence)
  if (!all(ok)) {
    stop(sum(!ok), " development sentences do not start with their own sentence, e.g. rowid ",
         paste(head(s$rowid[!ok]), collapse = ", "), call. = FALSE)
  }
  s$next_sentence <- trimws(substring(s$expanded, nchar(s$sentence) + 1))
  write.csv(s[order(s$rowid), c("rowid", "sentence", "next_sentence")], dev_split_path, row.names = FALSE)
  message("Saved ", dev_split_path, ": ", nrow(s), " sentences, ",
          sum(s$next_sentence == ""), " without a next sentence")
}

# ── 3: judge ─────────────────────────────────────────────────────────────────
if (step == "judge") {
  set_name <- args[2]
  if (is.na(set_name) || !set_name %in% c("dev", "test")) {
    stop("Give the set: judge dev <batch> or judge test final", call. = FALSE)
  }
  if (set_name == "test" && !any(c("final", "rows") %in% args)) {
    stop("The test set is for the final test only; run 'judge test final' ",
         "(or 'judge test rows <file>' to judge chosen test sentences again)", call. = FALSE)
  }

  # LLM settings. Keys are read from the .Renviron in OneDrive Documents,
  # which Rscript does not read by itself.
  readRenviron("C:/Users/dlakens/OneDrive - TU Eindhoven/Documents/.Renviron")
  MODEL <- Sys.getenv("ROUND2_MODEL", "ollama/gpt-oss:20b-capped")
  if (startsWith(MODEL, "ollama/")) {
    # Local port 11435, not Ollama's usual 11434: a local Ollama on this
    # laptop also answers at localhost:11434 and lacks the model (on 14 Nov
    # 2026 the first batch run reached it instead of the workspace).
    # (11436 for the second Ollama on the workspace, see setup120b)
    tunnel_port <- if (Sys.getenv("ROUND2_REMOTE_PORT", "11434") == "11434") 11435 else 11436
    ollama_url <- paste0("http://localhost:", tunnel_port)
    Sys.setenv(OLLAMA_BASE_URL = ollama_url)
    ollama_up <- function() {
      # up only when this Ollama has the model, so it is the workspace's
      tryCatch({
        tags <- httr2::request(paste0(ollama_url, "/api/tags")) |>
          httr2::req_timeout(5) |> httr2::req_perform() |> httr2::resp_body_json()
        sub("^ollama/", "", MODEL) %in% vapply(tags$models, function(m) m$name, "")
      }, error = function(e) FALSE)
    }
    if (!ollama_up()) {
      # open an SSH tunnel to the workspace's Ollama for as long as this runs
      message("Opening an SSH tunnel to ", gpu_host)
      tunnel <- processx::process$new(
        "ssh", c(ssh_args, "-N", "-o", "ExitOnForwardFailure=yes",
                 "-o", "ServerAliveInterval=30",
                 "-L", paste0(tunnel_port, ":127.0.0.1:", Sys.getenv("ROUND2_REMOTE_PORT", "11434")),
                 paste0("dlakens@", gpu_host)),
        stderr = "|")
      for (i in 1:30) {
        if (ollama_up() || !tunnel$is_alive()) break
        Sys.sleep(1)
      }
      if (!ollama_up()) {
        stop("No connection to Ollama on ", gpu_host, " (is the workspace running?) ",
             if (!tunnel$is_alive()) paste(tunnel$read_all_error(), collapse = " "),
             call. = FALSE)
      }
    }
  }
  if (startsWith(MODEL, "vllm/")) {
    Sys.setenv(VLLM_API_KEY = Sys.getenv("SPIKE_API_KEY"))
    options(metacheck.llm.vllm.base_url =
              "https://spike-gateway-runai-aiteam.inference.spike.tue.nl/v1")
  }
  llm_use(TRUE)
  llm_cache(TRUE)
  llm_model(MODEL)
  llm_max_calls(1000)
  # ROUND2_REASONING sets the reasoning effort (metacheck's default for
  # gpt-oss is "low"); a value other than "low" is added to the file name
  REASONING <- Sys.getenv("ROUND2_REASONING", "low")
  llm_reasoning(REASONING)
  # metacheck's key for stored answers leaves out the reasoning effort (it
  # travels outside `params`), so another effort would get the stored "low"
  # answers back (found 15 November 2026). Store nothing for other efforts.
  if (REASONING != "low") llm_cache(FALSE)

  # The module calls llm() itself; this version, found first by the module's
  # functions, also saves the model's reasoning (.reasoning) and, on a retry,
  # replaces the temperature. It does not change what the module asks.
  retry_params <- NULL
  mc_llm <- get("llm", envir = asNamespace("metacheck"))
  mod$llm <- function(..., params = list()) {
    if (!is.null(retry_params)) params <- utils::modifyList(params, retry_params)
    mc_llm(..., params = params, capture_reasoning = TRUE)
  }

  judge <- function(rows) {
    t0 <- Sys.time()
    done <- NULL
    todo <- rows
    for (attempt in 1:4) {
      retry_params <<- if (attempt == 1) NULL else list(temperature = 1)
      judged <- suppressWarnings(mod$.p_ci_llm_judge(todo, seed = 8675309 + attempt - 1))
      tab <- judged$table
      tab$attempt <- rep(attempt, nrow(tab))
      tab$model <- rep(judged$model %||% MODEL, nrow(tab))
      tab$structured <- rep(judged$structured, nrow(tab))
      ok <- !is.na(tab$misinterpreted)
      done <- dplyr::bind_rows(done, tab[ok, , drop = FALSE])
      todo <- todo[todo$rowid %in% tab$rowid[!ok], , drop = FALSE]
      if (nrow(todo) == 0) break
      message(sprintf("Pass %d: %d sentence(s) without a judgment; asking again at temperature 1",
                      attempt, nrow(todo)))
    }
    if (nrow(todo) > 0) done <- dplyr::bind_rows(done, tab[!ok, , drop = FALSE])
    retry_params <<- NULL
    done <- done[order(done$rowid), , drop = FALSE]
    list(table = done, failed = nrow(todo) > 0,
         secs = as.numeric(difftime(Sys.time(), t0, units = "secs")))
  }

  # development batch ----
  if (set_name == "dev") {
    batch <- suppressWarnings(as.integer(args[3]))
    if (is.na(batch) || batch < 1 || batch > N_BATCHES) {
      stop("Give a batch number from 1 to ", N_BATCHES, call. = FALSE)
    }
    dev <- read.csv(dev_path, stringsAsFactors = FALSE)
    # the sentence and the next sentence apart (step split), for module
    # versions that use them; version 1 ignores these columns
    if (file.exists(dev_split_path)) {
      split_tab <- read.csv(dev_split_path, stringsAsFactors = FALSE, na.strings = character(0))
      dev <- merge(dev, split_tab, by = "rowid", all.x = TRUE)
    }
    rows <- dev[dev$batch == batch, , drop = FALSE]
    if ("trial" %in% args) {
      rows <- do.call(rbind, lapply(split(rows, rows$database), head, 2))
    }
    # "rows <file>": judge only the sentences whose rowid is listed in that
    # CSV (column rowid), e.g. a problem set for quick rounds of changes
    subset_file <- if ("rows" %in% args) args[which(args == "rows") + 1] else NA
    if (!is.na(subset_file)) {
      keep <- read.csv(subset_file, stringsAsFactors = FALSE)$rowid
      rows <- rows[rows$rowid %in% keep, , drop = FALSE]
      message(nrow(rows), " sentences from ", subset_file)
    }
    res <- judge(rows)
    tab <- res$table
    n_missing <- sum(is.na(tab$misinterpreted))
    message(sprintf("Batch %d: %d sentences in %.0f s (%.1f s each); %d without a judgment, %d flagged",
                    batch, nrow(rows), res$secs, res$secs / nrow(rows), n_missing,
                    sum(tab$misinterpreted, na.rm = TRUE)))
    if ("trial" %in% args) {
      message(sprintf("At this speed a batch of 360 takes about %.0f minutes",
                      res$secs / nrow(rows) * 360 / 60))
      quit(save = "no")
    }
    if (res$failed || n_missing > 0) {
      stop("Not saved: run again to ask only for the missing judgments", call. = FALSE)
    }
    version <- substr(unname(tools::md5sum(module_path)), 1, 8)
    tab$module_version <- version
    tab <- tab[order(tab$rowid), ]
    # the model is part of the name unless it is the default one
    model_tag <- if (MODEL == "ollama/gpt-oss:20b-capped") "" else
      paste0("_", gsub("[^A-Za-z0-9.]+", "-", sub("^[a-z]+/", "", MODEL)))
    if (REASONING != "low") model_tag <- paste0(model_tag, "_", REASONING)
    f <- if (is.na(subset_file)) {
      file.path(dev_dir, sprintf("batch%02d_%s%s.csv", batch, version, model_tag))
    } else {
      file.path(dev_dir, sprintf("%s_%s%s.csv",
                                 tools::file_path_sans_ext(basename(subset_file)), version, model_tag))
    }
    write.csv(tab, f, row.names = FALSE)
    message("Saved: ", f)
  }

  # chosen test sentences again ----
  # "judge test rows <file>" (22 December 2026): judge only the test sentences
  # whose rowid is listed in that CSV (column rowid), with the module version
  # chosen by ROUND2_MODULE, e.g. to compare a new prompt with the human codes
  # made in validation_tool/. Writes round2/rerun/<file>_<version>.csv and
  # leaves the final test results untouched.
  if (set_name == "test" && "rows" %in% args) {
    subset_file <- args[which(args == "rows") + 1]
    if (is.na(subset_file) || !file.exists(subset_file)) stop("Give an existing CSV after 'rows'", call. = FALSE)
    test <- read.csv(test_path, stringsAsFactors = FALSE)
    split_tab <- read.csv(test_split_path, stringsAsFactors = FALSE, na.strings = character(0))
    test <- merge(test, split_tab, by = "rowid", all.x = TRUE)
    keep <- read.csv(subset_file, stringsAsFactors = FALSE)$rowid
    rows <- test[test$rowid %in% keep, , drop = FALSE]
    message(nrow(rows), " test sentences from ", subset_file, ", module ", module_path)
    res <- judge(rows)
    tab <- res$table
    n_missing <- sum(is.na(tab$misinterpreted))
    message(sprintf("%d sentences in %.0f s (%.1f s each); %d without a judgment, %d flagged",
                    nrow(rows), res$secs, res$secs / nrow(rows), n_missing,
                    sum(tab$misinterpreted, na.rm = TRUE)))
    if (res$failed || n_missing > 0) {
      stop("Not saved: run again to ask only for the missing judgments", call. = FALSE)
    }
    version <- substr(unname(tools::md5sum(module_path)), 1, 8)
    tab$module_version <- version
    rerun_dir <- file.path(out_dir, "rerun")
    dir.create(rerun_dir, showWarnings = FALSE)
    model_tag <- if (MODEL == "ollama/gpt-oss:20b-capped") "" else
      paste0("_", gsub("[^A-Za-z0-9.]+", "-", sub("^[a-z]+/", "", MODEL)))
    if (REASONING != "low") model_tag <- paste0(model_tag, "_", REASONING)
    f <- file.path(rerun_dir, sprintf("%s_%s%s.csv", tools::file_path_sans_ext(basename(subset_file)), version, model_tag))
    write.csv(tab[order(tab$rowid), ], f, row.names = FALSE)
    message("Saved: ", f)
    quit(save = "no")
  }

  # final test ----
  if (set_name == "test") {
    test <- read.csv(test_path, stringsAsFactors = FALSE)
    # the sentence and the next sentence apart (step "split test"), which
    # module version 2 and later need
    if (file.exists(test_split_path)) {
      split_tab <- read.csv(test_split_path, stringsAsFactors = FALSE, na.strings = character(0))
      test <- merge(test, split_tab, by = "rowid", all.x = TRUE)
    }
    version <- substr(unname(tools::md5sum(module_path)), 1, 8)
    for (db in databases) {
      f <- file.path(judged_dir, paste0(db, ".rds"))
      if (file.exists(f)) {
        message(db, ": already done")
        next
      }
      rows <- test[test$database == db, , drop = FALSE]
      res <- judge(rows)
      n_missing <- sum(is.na(res$table$misinterpreted))
      if (res$failed || n_missing > 0) {
        # Not saved: the answers that did come back are in the LLM cache, so
        # the next run asks only for the missing ones.
        stop(sprintf("%s: %d of %d sentences got no judgment; run again later",
                     db, n_missing, nrow(rows)), call. = FALSE)
      }
      res$table$module_version <- version
      saveRDS(res$table, f)
      message(sprintf("%s: %d sentences judged, %d flagged (%.1f min)", db, nrow(rows),
                      sum(res$table$misinterpreted, na.rm = TRUE), res$secs / 60))
    }
    all <- dplyr::bind_rows(lapply(databases, function(db)
      readRDS(file.path(judged_dir, paste0(db, ".rds")))))
    all <- all[order(all$rowid), ]
    write.csv(all, test_judged_path, row.names = FALSE)
    message("\nSaved: ", test_judged_path)
  }
}

# ── 4: excel ─────────────────────────────────────────────────────────────────
# A workbook for manual coding of the final test: per sentence the module's
# judgment and the blind Claude reviewers' judgment (made under the rules in
# round2/review_instructions_20261115.md), with empty columns for a human
# coder. Sorted so the sentences most worth coding come first: the two
# disagree, then both flagged, then the rest. Needs round2_test_judged.csv
# (judge test final) and round2/reference_test_rules20261115.csv (the
# combined reviews). Writes round2/round2_test_for_coding.xlsx.
if (step == "excel") {
  ref_path <- file.path(out_dir, "reference_test_rules20261115.csv")
  out_xlsx <- file.path(out_dir, "round2_test_for_coding.xlsx")
  x <- read.csv(test_judged_path, stringsAsFactors = FALSE)
  ref <- read.csv(ref_path, stringsAsFactors = FALSE)
  d <- merge(x, ref[, c("rowid", "misinterpreted", "category", "certainty", "quoted_claim", "why")],
             by = "rowid", suffixes = c("", "_claude"))
  stopifnot(nrow(d) == nrow(x), nrow(d) == nrow(ref))
  sheet <- data.frame(
    rowid = d$rowid, database = d$database, paper_id = d$paper_id, stratum = d$stratum,
    statistic = mod$.p_ci_label_stat(d$stat_text),
    sentence = d$sentence, next_sentence = d$next_sentence,
    model_misinterpreted = d$misinterpreted, model_category = d$misinterpretation_type,
    model_quoted_claim = d$quoted_claim, model_explanation = d$explanation,
    model_feedback = d$feedback,
    claude_misinterpreted = d$misinterpreted_claude, claude_category = d$category,
    claude_certainty = d$certainty, claude_quoted_claim = d$quoted_claim_claude, claude_why = d$why,
    agree = d$misinterpreted %in% TRUE == d$misinterpreted_claude,
    fable_misinterpreted = NA, fable_category = NA_character_, fable_certainty = NA_character_,
    fable_why = NA_character_,
    human_misinterpreted = NA, human_category = NA, human_notes = NA,
    stringsAsFactors = FALSE
  )
  sheet$model_category[!(sheet$model_misinterpreted %in% TRUE)] <- NA
  # A third, blind judgment of every test sentence by Claude Fable 5.2
  # (same rules as the first review), when that file exists
  fable_path <- file.path(out_dir, "fable_review_test.csv")
  if (file.exists(fable_path)) {
    fb <- read.csv(fable_path, stringsAsFactors = FALSE)
    i <- match(fb$rowid, sheet$rowid)
    stopifnot(!anyNA(i))
    sheet$fable_misinterpreted[i] <- fb$misinterpreted
    sheet$fable_category[i] <- fb$category
    sheet$fable_certainty[i] <- fb$certainty
    sheet$fable_why[i] <- fb$why
  }
  # first the sentences on which the module, the first review and Fable do
  # not all agree, then those all flagged, then the rest
  differs <- !sheet$agree | (!is.na(sheet$fable_misinterpreted) &
                               sheet$fable_misinterpreted != sheet$claude_misinterpreted)
  priority <- ifelse(differs, 1, ifelse(sheet$model_misinterpreted %in% TRUE, 2, 3))
  sheet <- sheet[order(priority, sheet$database, sheet$rowid), ]
  sheet$coding_order <- seq_len(nrow(sheet))
  sheet <- sheet[, c("coding_order", setdiff(names(sheet), "coding_order"))]

  cats <- names(mod$.p_ci_categories())
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, "to_code")
  openxlsx::writeData(wb, "to_code", sheet)
  openxlsx::freezePane(wb, "to_code", firstRow = TRUE)
  widths <- c(coding_order = 8, rowid = 7, database = 10, paper_id = 16, stratum = 8, statistic = 18,
              sentence = 60, next_sentence = 40, model_misinterpreted = 10, model_category = 18,
              model_quoted_claim = 35, model_explanation = 45, model_feedback = 30,
              claude_misinterpreted = 10, claude_category = 18, claude_certainty = 10,
              claude_quoted_claim = 35, claude_why = 40, agree = 8,
              fable_misinterpreted = 10, fable_category = 18, fable_certainty = 10, fable_why = 45,
              human_misinterpreted = 12, human_category = 18, human_notes = 40)
  openxlsx::setColWidths(wb, "to_code", cols = seq_len(ncol(sheet)), widths = widths[names(sheet)])
  wrap <- openxlsx::createStyle(wrapText = TRUE, valign = "top")
  openxlsx::addStyle(wb, "to_code", wrap, rows = 2:(nrow(sheet) + 1), cols = seq_len(ncol(sheet)), gridExpand = TRUE)
  human_style <- openxlsx::createStyle(fgFill = "#FFF2CC", wrapText = TRUE, valign = "top")
  hc <- match(c("human_misinterpreted", "human_category", "human_notes"), names(sheet))
  openxlsx::addStyle(wb, "to_code", human_style, rows = 1:(nrow(sheet) + 1), cols = hc, gridExpand = TRUE)
  # drop-down lists for the two coded columns
  openxlsx::addWorksheet(wb, "lists")
  openxlsx::writeData(wb, "lists", data.frame(value = c("TRUE", "FALSE")), startCol = 1)
  openxlsx::writeData(wb, "lists", data.frame(category = cats), startCol = 2)
  openxlsx::dataValidation(wb, "to_code", cols = hc[1], rows = 2:(nrow(sheet) + 1),
                           type = "list", value = "'lists'!$A$2:$A$3")
  openxlsx::dataValidation(wb, "to_code", cols = hc[2], rows = 2:(nrow(sheet) + 1),
                           type = "list", value = sprintf("'lists'!$B$2:$B$%d", length(cats) + 1))
  # the categories and the rules the Claude reviewers followed
  catdef <- mod$.p_ci_categories()
  openxlsx::addWorksheet(wb, "categories")
  openxlsx::writeData(wb, "categories", data.frame(category = names(catdef), definition = unname(catdef)))
  openxlsx::setColWidths(wb, "categories", cols = 1:2, widths = c(32, 140))
  openxlsx::addStyle(wb, "categories", wrap, rows = 2:(length(catdef) + 1), cols = 2)
  openxlsx::addWorksheet(wb, "review_rules")
  openxlsx::writeData(wb, "review_rules",
                      data.frame(rules = readLines(file.path(out_dir, "review_instructions_20261115.md"), warn = FALSE)))
  openxlsx::setColWidths(wb, "review_rules", cols = 1, widths = 160)
  openxlsx::saveWorkbook(wb, out_xlsx, overwrite = TRUE)
  message(sprintf("Saved %s: %d sentences; %d with a disagreement first, then %d flagged by all",
                  out_xlsx, nrow(sheet), sum(priority == 1), sum(priority == 2)))
}
