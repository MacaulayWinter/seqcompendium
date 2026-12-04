# E2 (approved 2026-11-29, option A): an empty negative control (every count 0) is a clean blank, so it stays in the
# contaminant check (Q0) instead of vanishing with the empty samples (D49); and the engine says when no usable blank
# remains. Every other question still leaves controls out. Written before the code it judges. Invented data only.
# The details below are provisional until the user confirms them: PENDING USER CONFIRMATION
#   - a usable negative control is a declared one that has data in the layer, or that was dropped for a total of 0;
#   - empty controls are kept only in what Q0 reads;
#   - where no usable blank remains, Q0 for that layer is not testable, with a reason in the leads and the report.

NOUSE <- "no usable negative control"

zero_samples <- function(b, samples) edit(b, LAYER, function(x) { x$value[x$sample %in% samples] <- "0"; x })
drop_samples <- function(b, samples) edit(b, LAYER, function(x) x[!x$sample %in% samples, ])
q0_of <- function(o) utils::read.csv(file.path(o, "03_results", "Q0_contaminants", "results.csv"), stringsAsFactors = FALSE)
q0_lead <- function(o) { l <- csv_of(o, "05_leads/leads.csv"); l[l$question == "Q0", ] }
csv_of <- function(o, f) utils::read.csv(file.path(o, f), stringsAsFactors = FALSE)
report_text_e2 <- function(o) paste(readLines(file.path(o, "report", "compendium_report.md"), warn = FALSE), collapse = "\n")
run_quiet <- function(b) { o <- out_dir(); suppressMessages(suppressWarnings(run_compendium(b, o))); o }

# ---- what the layer remembers --------------------------------------------------------------------------------------

test_that("check_layers still drops empty samples from the layer, and now remembers which ones", {
  b <- zero_samples(toy("main"), c("BLANK1", "BLANK2"))
  bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md)
  L <- lc$layers[[1]]
  expect_false(any(c("BLANK1", "BLANK2") %in% L$data$sample))
  expect_setequal(L$empty, c("BLANK1", "BLANK2"))
  expect_match(paste(lc$notes$message, collapse = " "), "BLANK1", fixed = TRUE)   # the input-check note is unchanged
  b2 <- toy("main"); bb2 <- read_bundle(b2); lc2 <- check_layers(bb2$layers, check_guide(bb2$md, bb2$guide)$md)
  expect_length(lc2$layers[[1]]$empty, 0)
})

# ---- the contaminant check -------------------------------------------------------------------------------------------

test_that("two empty blanks: Q0 still runs, with the blanks as clean blanks, and the lead row says so", {
  o <- run_quiet(zero_samples(toy("main"), c("BLANK1", "BLANK2")))
  q0 <- q0_of(o)
  expect_gt(nrow(q0), 0); expect_true(all(q0$prevalence_in_negatives == 0)); expect_false(any(q0$possible_contaminant))
  l <- q0_lead(o); expect_equal(nrow(l), 1); expect_identical(l$status, "described")
  expect_match(l$caveats, "2 negative control(s) had no counts in the supplied table and were counted as clean blanks", fixed = TRUE)
  expect_match(report_text_e2(o), "2 negative control(s) had no counts in the supplied table and were counted as clean blanks", fixed = TRUE)
})

test_that("one empty blank, one with counts: both count, so prevalence in the negatives is out of two", {
  a <- run_quiet(toy("main")); b <- run_quiet(zero_samples(toy("main"), "BLANK1"))
  qa <- q0_of(a); qb <- q0_of(b)
  contam <- qa$feature[qa$prevalence_in_negatives == 1]
  expect_gt(length(contam), 0)
  expect_true(all(qb$prevalence_in_negatives[qb$feature %in% contam] <= 0.5))
  expect_true(all(qb$prevalence_in_negatives <= 0.5))
  expect_match(q0_lead(b)$caveats, "1 negative control(s) had no counts in the supplied table and were counted as clean blanks", fixed = TRUE)
})

# Added after the first container run: decontam itself leaves out all-zero samples (with a warning the engine
# silences), so a blank could be counted in the prevalence column and still be missing from the test. The two bundles
# below differ only in one feature's presence in one blank, so every other feature's score must be the same.
test_that("an empty blank takes part in the contaminant test itself, not only in the prevalence column", {
  one_count <- function(b, sample, feature) edit(b, LAYER, function(x) { x$value[x$sample == sample] <- "0"; x$value[x$sample == sample & x$feature == feature] <- "1"; x })
  qa <- q0_of(run_quiet(toy("main"))); f <- qa$feature[1]
  empty <- q0_of(run_quiet(zero_samples(toy("main"), "BLANK1"))); nearly <- q0_of(run_quiet(one_count(toy("main"), "BLANK1", f)))
  expect_setequal(empty$feature, qa$feature)   # nothing added to or lost from the results
  e <- empty[empty$feature != f, ]; n <- nearly[match(e$feature, nearly$feature), ]
  expect_gt(sum(!is.na(e$decontam_score)), 0)
  expect_equal(e$decontam_score, n$decontam_score)
  expect_identical(e$possible_contaminant, n$possible_contaminant)
})

test_that("every blank empty: the test is still run against them, and nothing is flagged", {
  q0 <- q0_of(run_quiet(zero_samples(toy("main"), c("BLANK1", "BLANK2"))))
  tested <- q0$decontam_score[q0$prevalence_in_study_samples > 0.2]
  expect_gt(length(tested), 0); expect_false(anyNA(tested)); expect_true(all(tested >= 0.5))
  expect_false(any(q0$possible_contaminant)); expect_setequal(q0$feature, q0_of(run_quiet(toy("main")))$feature)
})

test_that("blanks that all have counts: Q0 is as it was, with no mention of empty blanks", {
  x <- run_fixture("main"); l <- res_csv(x, "05_leads/leads.csv"); l <- l[l$question == "Q0", ]
  expect_no_match(l$caveats, "no counts", fixed = TRUE)
  expect_match(l$caveats, "features flagged as possible contaminants", fixed = TRUE)
})

test_that("no usable blank remains: Q0 is not testable for the layer, with the reason, and the run finishes", {
  o <- run_quiet(drop_samples(toy("main"), c("BLANK1", "BLANK2")))
  l <- q0_lead(o); expect_equal(nrow(l), 1); expect_identical(l$status, "not_testable")
  expect_match(l$caveats, NOUSE, fixed = TRUE); expect_match(l$caveats, "toy_counts", fixed = TRUE)
  expect_match(report_text_e2(o), NOUSE, fixed = TRUE)
  expect_false(file.exists(file.path(o, "03_results", "Q0_contaminants", "results.csv")))
  expect_true(file.exists(file.path(o, "05_leads", "leads.csv")))
})

test_that("a design with no negative control declared keeps its own message", {
  o <- run_quiet(toy("no_controls")); l <- csv_of(o, "05_leads/leads.csv"); l <- l[l$question == "Q0", ]
  expect_identical(l$status, "not_testable"); expect_match(l$caveats, "no negative control samples", fixed = TRUE)
})

# ---- nothing else changes ---------------------------------------------------------------------------------------------

test_that("empty controls stay out of every other question", {
  o <- run_quiet(zero_samples(toy("main"), c("BLANK1", "BLANK2")))
  for (f in c("03_results/Q1_describe/results.csv", "03_results/Q2_alpha/per_sample.csv")) {
    x <- utils::read.csv(file.path(o, f), stringsAsFactors = FALSE)
    expect_false(any(grepl("BLANK", unlist(x))), label = f)
  }
  l <- csv_of(o, "05_leads/leads.csv"); expect_false(any(l$question %in% c("Q2", "Q3", "Q4") & grepl("BLANK", l$caveats)))
})
