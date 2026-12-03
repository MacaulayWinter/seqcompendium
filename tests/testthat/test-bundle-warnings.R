# E1: the engine prints the warnings a bundle supplies, and labels differential abundance "not validated"
# (approved 2026-11-29, option A; the form below is provisional until the user confirms it: PENDING USER CONFIRMATION).
# Written before the code it judges. Invented data only.
#   1. the label is on every run, from one constant (DA_LABEL);
#   2. on leads rows of Q4, Q6 per-feature change and Q7, and in the report's Q4, Q6, Q7 sections and its top;
#   3. bundle warnings: full text once in the report and in 00_input_check/bundle_warnings.csv; every leads row gets the
#      flag `bundle_warnings` and a short caveat; no `warnings` key means no flag, file or block;
#      a warning that is not text is shown as given and noted in the input check.

WARNINGS <- list("Counts hold only detected genes.", "Check <b>this</b> & `that`.", 42, list(a = 1))
SHORT <- "the bundle supplied 4 warning(s): see the report and 00_input_check/bundle_warnings.csv"

with_warnings <- function(b, w) { m <- yaml::read_yaml(file.path(b, "manifest.yaml")); m$warnings <- w; yaml::write_yaml(m, file.path(b, "manifest.yaml")); b }
csv_of <- function(o, f) utils::read.csv(file.path(o, f), stringsAsFactors = FALSE)
report_text <- function(o) paste(readLines(file.path(o, "report", "compendium_report.md"), warn = FALSE), collapse = "\n")
section_of <- function(txt, q) { p <- strsplit(txt, "\n## ", fixed = TRUE)[[1]]; p[grepl(sprintf("^[0-9]+\\. %s\\.", q), p)] }
flags_of <- function(l) ifelse(is.na(l$flags), "", l$flags)
# longitudinal run: Q6 per-feature rows are every Q6 row that is not about the whole community
da_rows <- function(l) l$question %in% c("Q4", "Q7") | (l$question == "Q6" & !grepl("^whole community", l$feature))

# ---- reading the warnings -----------------------------------------------------------------------------------------

test_that("the wording and the names are kept in one place", {
  expect_true(is.character(STATUS_SENTENCE) && length(STATUS_SENTENCE) == 1 && nzchar(STATUS_SENTENCE))
  expect_true(is.character(DA_LABEL) && length(DA_LABEL) == 1 && nzchar(DA_LABEL))
  expect_match(DA_LABEL, "differential abundance", ignore.case = TRUE); expect_match(DA_LABEL, "not validated", ignore.case = TRUE)
  expect_identical(BUNDLE_WARNINGS_FILE, "00_input_check/bundle_warnings.csv")
  expect_identical(BUNDLE_WARNINGS_FLAG, "bundle_warnings"); expect_true(nzchar(DA_FLAG))
})

test_that("bundle_warnings: none means NULL; text is kept as written; other values are shown as given", {
  expect_null(bundle_warnings(list())); expect_null(bundle_warnings(list(warnings = NULL))); expect_null(bundle_warnings(list(warnings = list())))
  w <- bundle_warnings(list(warnings = WARNINGS))
  expect_equal(nrow(w), 4); expect_equal(w$number, 1:4)
  expect_identical(w$warning[1:2], c("Counts hold only detected genes.", "Check <b>this</b> & `that`."))
  expect_identical(w$warning[3], "42"); expect_match(w$warning[4], "a = 1", fixed = TRUE)
  expect_identical(w$text, c(TRUE, TRUE, FALSE, FALSE))
  expect_null(bundle_warnings_note(bundle_warnings(list(warnings = list("only text")))))
  n <- bundle_warnings_note(w); expect_identical(n$status, "note"); expect_match(n$message, "3, 4", fixed = TRUE)
})

# ---- a whole run with no warnings ----------------------------------------------------------------------------------

test_that("the engine's overall status line is in every report, once, near the top, apart from the label (PENDING USER: it widens the approved wording)", {
  x <- run_fixture("main"); txt <- report_text(x$o)
  expect_equal(lengths(regmatches(txt, gregexpr(STATUS_SENTENCE, txt, fixed = TRUE))), 1)
  expect_match(paste(utils::head(strsplit(txt, "\n")[[1]], 12), collapse = "\n"), STATUS_SENTENCE, fixed = TRUE)
  l <- res_csv(x, "05_leads/leads.csv"); expect_false(any(grepl(STATUS_SENTENCE, c(l$caveats, l$flags), fixed = TRUE)))
})

test_that("no warnings key: no flag, no file, no block; the label is still there", {
  x <- run_fixture("main"); l <- res_csv(x, "05_leads/leads.csv")
  expect_false(file.exists(file.path(x$o, BUNDLE_WARNINGS_FILE)))
  expect_false(any(grepl(BUNDLE_WARNINGS_FLAG, flags_of(l), fixed = TRUE)))
  expect_false(any(grepl("the bundle supplied", l$caveats, fixed = TRUE)))
  txt <- report_text(x$o); expect_no_match(txt, "Warnings supplied with the bundle", fixed = TRUE)
  # the label: on the rows of Q4, Q6 per-feature change and Q7 (tested or not), on no others
  expect_true(all(grepl(DA_FLAG, flags_of(l)[da_rows(l)], fixed = TRUE)))
  expect_false(any(grepl(DA_FLAG, flags_of(l)[!da_rows(l)], fixed = TRUE)))
  tested <- da_rows(l) & l$status %in% c("lead", "no_evidence")
  expect_gt(sum(tested), 0); expect_true(all(grepl(DA_LABEL, l$caveats[tested], fixed = TRUE)))
  expect_false(any(grepl(DA_LABEL, l$caveats[!da_rows(l)], fixed = TRUE)))
  expect_match(paste(utils::head(strsplit(txt, "\n")[[1]], 12), collapse = "\n"), DA_LABEL, fixed = TRUE)
  for (q in c("Q4", "Q6", "Q7")) expect_match(section_of(txt, q), DA_LABEL, fixed = TRUE, label = q)
  for (q in c("Q0", "Q2", "Q3")) expect_no_match(section_of(txt, q), DA_LABEL, fixed = TRUE, label = q)
})

# ---- a whole run with warnings -------------------------------------------------------------------------------------

test_that("with warnings: full text once in the report and in the file; every leads row flagged with the short caveat", {
  b <- with_warnings(toy("main"), WARNINGS); o <- out_dir(); suppressMessages(suppressWarnings(run_compendium(b, o)))
  f <- utils::read.csv(file.path(o, BUNDLE_WARNINGS_FILE), stringsAsFactors = FALSE)
  expect_equal(nrow(f), 4); expect_identical(f$warning, c("Counts hold only detected genes.", "Check <b>this</b> & `that`.", "42", "list(a = 1)")); expect_equal(f$number, 1:4)
  expect_identical(f$text, c(TRUE, TRUE, FALSE, FALSE))
  l <- csv_of(o, "05_leads/leads.csv")
  expect_true(all(grepl(BUNDLE_WARNINGS_FLAG, flags_of(l), fixed = TRUE)))
  expect_true(all(grepl(SHORT, l$caveats, fixed = TRUE)))
  expect_false(any(grepl("Counts hold only", l$caveats, fixed = TRUE)))
  expect_identical(names(l), c("lead_id", "tier", "rank", "status", "question", "layer", "feature", "contrast", "timepoint", "block", "effect", "effect_unit", "ci_low", "ci_high",
                               "p", "q", "p_floor", "n_per_group", "method", "method_role", "agreement", "agreement_label", "loo_stable", "min_detectable_effect", "caveats", "flags", "result_file"))
  txt <- report_text(o)
  expect_equal(lengths(regmatches(txt, gregexpr("Counts hold only detected genes.", txt, fixed = TRUE))), 1)
  expect_match(txt, "Warnings supplied with the bundle", fixed = TRUE)
  expect_match(txt, "Check <b>this</b> & `that`.", fixed = TRUE)   # kept as text, not interpreted (shown in a code span)
  expect_match(txt, "``Check <b>this</b> & `that`.``", fixed = TRUE)
  expect_match(paste(utils::head(strsplit(txt, "\n")[[1]], 14), collapse = "\n"), "Warnings supplied with the bundle", fixed = TRUE)
  html <- file.path(o, "report", "compendium_report.html")
  if (file.exists(html)) expect_no_match(paste(readLines(html, warn = FALSE), collapse = "\n"), "<b>this</b>", fixed = TRUE)
  ck <- csv_of(o, "00_input_check/bundle_check.csv"); n <- ck[ck$check == "bundle warnings", ]
  expect_equal(nrow(n), 1); expect_identical(n$status, "note"); expect_match(n$message, "3, 4", fixed = TRUE)
})

test_that("a manifest with only text warnings has no input-check note", {
  b <- with_warnings(toy("calib"), list("one", "two")); o <- out_dir(); suppressMessages(suppressWarnings(run_compendium(b, o)))
  ck <- csv_of(o, "00_input_check/bundle_check.csv"); expect_false("bundle warnings" %in% ck$check)
  l <- csv_of(o, "05_leads/leads.csv"); expect_true(all(grepl("the bundle supplied 2 warning(s)", l$caveats, fixed = TRUE)))
  expect_equal(nrow(utils::read.csv(file.path(o, BUNDLE_WARNINGS_FILE))), 2)
})

# ---- nothing else changes ------------------------------------------------------------------------------------------

test_that("a snapshot run: Q4 and Q7 carry the label; Q6 (not asked) and everything else do not", {
  x <- run_fixture("calib"); l <- res_csv(x, "05_leads/leads.csv")
  expect_true(all(grepl(DA_FLAG, flags_of(l)[l$question %in% c("Q4", "Q7")], fixed = TRUE)))
  expect_false(any(grepl(DA_FLAG, flags_of(l)[!l$question %in% c("Q4", "Q7")], fixed = TRUE)))
})
