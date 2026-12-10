# A longitudinal comparison with a missing or zero denominator (E5, approved 2026-11-30; output form approved
# 2026-12-01, "Approve B+"): the whole layer x predictor x block is not testable, with one Q4 row, one Q6 feature
# change row and the Q7 rows saying why; nothing is fitted for it. Written before the code it judges. Invented data only.

REASON <- "a denominator is missing, zero, negative or not a finite number for a sample in this comparison"
ADVICE <- "Give every sample a denominator, or none."
DEN <- "layers/toy_counts_denominators.tsv"

set_den <- function(b, value, sample = "S02_T1", file = DEN) edit(b, file, function(x) { x$total_reads[x$sample == sample] <- value; x })

# A second layer, a copy of the first with its own files, so one run holds two longitudinal comparisons.
two_layers <- function() {
  b <- toy("main")
  for (f in c("layers/toy_counts.tsv", DEN)) file.copy(file.path(b, f), file.path(b, sub("toy_counts", "toy_two", f)))
  m <- yaml::read_yaml(file.path(b, "manifest.yaml")); L <- m$layers[[1]]
  L$name <- "toy_two"; L$file <- "layers/toy_two.tsv"; L$denominators$file <- "layers/toy_two_denominators.tsv"
  m$layers <- list(m$layers[[1]], L); yaml::write_yaml(m, file.path(b, "manifest.yaml"))
  b
}

long_input <- function(b) {
  bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(lus = long_units(lc$layers, des, design_cells(des)), layers = lc$layers, des = des)
}
errlog_long <- function() { o <- tempfile("out"); errors_start(o); o }
errors_of <- function(o) utils::read.csv(file.path(o, "provenance", "errors.csv"), stringsAsFactors = FALSE)
FIT_PLACES <- "^mixed model|^Q4 |^Q6 fallback"

full_run <- function(b) { o <- out_dir(); suppressMessages(suppressWarnings(run_compendium(b, o))); o }
csv_of <- function(o, f) utils::read.csv(file.path(o, f), stringsAsFactors = FALSE)

# ---- the fits ----------------------------------------------------------------------------------------------------

for (value in c("", "0")) local({
  value <- value
  label <- if (nzchar(value)) "zero" else "blank"

  test_that(sprintf("%s denominator: nothing is fitted for the comparison, and one skipped row says why", label), {
    x <- long_input(set_den(toy("main"), value)); o <- errlog_long(); on.exit(errors_stop())
    testthat::local_mocked_bindings(fit_glmm_nb = function(...) stop("a model was fitted"), long_agreement = function(...) stop("agreement was run"),
                                    describe_lefse = function(...) stop("LEfSe was run"))
    q <- q4_long(x$lus, x$layers, x$des, NULL)
    for (n in c("results", "change", "checks", "agreement", "describe")) expect_null(q[[n]])
    expect_equal(nrow(q$skipped), 1)
    expect_identical(q$skipped$reason, REASON)
    expect_identical(q$skipped$contrast, "all contrasts"); expect_identical(q$skipped$timepoint, "all")
    expect_identical(q$skipped$predictor, "group"); expect_identical(q$skipped$layer, "toy_counts")
    expect_equal(nrow(errors_of(o)), 0)
  })

  test_that(sprintf("%s denominator: the Q6 feature-change agreement is not run", label), {
    x <- long_input(set_den(toy("main"), value))
    expect_null(change_agreement_features(x$lus, x$layers))
  })

  test_that(sprintf("%s denominator: longitudinal leave-one-out makes no refit", label), {
    x <- long_input(set_den(toy("main"), value)); o <- errlog_long(); on.exit(errors_stop())
    testthat::local_mocked_bindings(long_refit = function(...) stop("a leave-one-out refit was made"))
    lead <- data.frame(layer = "toy_counts", predictor = "group", block = x$lus[[1]]$block, feature = "toyG01", effect = 1, p = 0.001, status = "lead", method_id = "L02")
    r4 <- loo_long(cbind(lead, contrast = "treated vs control", timepoint = "T1"), x$lus, x$layers, x$des, NULL, "q4")
    expect_identical(r4$loo_stable, paste("not run:", REASON))
    r6 <- loo_long(cbind(lead, group = "treated", change = "T1 vs T0"), x$lus, x$layers, x$des, NULL, "q6f")
    expect_identical(r6$loo_stable, paste("not run:", REASON))
    expect_equal(nrow(errors_of(o)), 0)
  })

  # ---- a whole run -----------------------------------------------------------------------------------------------

  test_that(sprintf("%s denominator: a whole run finishes with one Q4 row, one Q6 feature row and the Q7 rows not testable", label), {
    o <- full_run(set_den(toy("main"), value))
    l <- csv_of(o, "05_leads/leads.csv")
    q4 <- l[l$question == "Q4", ]; q6 <- l[l$question == "Q6" & !grepl("^whole community", l$feature), ]; q7 <- l[l$question == "Q7", ]
    for (r in list(q4, q6)) {
      expect_equal(nrow(r), 1); expect_identical(r$status, "not_testable"); expect_identical(r$caveats, REASON)
      expect_identical(r$contrast, "group: all contrasts"); expect_identical(r$timepoint, "all"); expect_identical(r$feature, "all")
    }
    expect_equal(nrow(q7), 2); expect_setequal(q7$timepoint, c("T0", "T1"))
    expect_true(all(q7$status == "not_testable" & q7$caveats == REASON))
    for (f in c("03_results/Q4_differential/results.csv", "03_results/Q4_differential/diagnostics.csv", "03_results/Q6_change/features.csv",
                "03_results/Q7_sets/results.csv", "04_agreement/Q4.csv", "04_agreement/Q4_describe_only.csv", "04_agreement/Q6_features.csv"))
      expect_false(file.exists(file.path(o, f)), label = f)
    for (f in c("03_results/Q6_change/alpha.csv", "03_results/Q6_change/composition.csv")) expect_true(file.exists(file.path(o, f)), label = f)
    e <- errors_of(o); expect_false(any(grepl(FIT_PLACES, e$place)))
    report <- paste(readLines(file.path(o, "report", "compendium_report.md"), warn = FALSE), collapse = "\n")
    expect_match(report, REASON, fixed = TRUE); expect_match(report, ADVICE, fixed = TRUE)
  })
})

test_that("two comparisons, one guarded: the other's results, agreement and leads are unchanged", {
  clean <- full_run(two_layers()); guarded <- full_run(set_den(two_layers(), ""))
  files <- c("03_results/Q4_differential/results.csv", "03_results/Q4_differential/diagnostics.csv", "03_results/Q6_change/features.csv",
             "03_results/Q7_sets/results.csv", "04_agreement/Q4.csv", "04_agreement/Q4_describe_only.csv", "04_agreement/Q6_features.csv", "04_agreement/Q7.csv")
  for (f in files) {
    a <- csv_of(clean, f); b <- csv_of(guarded, f)
    expect_false(any(b$layer == "toy_counts"), label = f)
    a <- a[a$layer == "toy_two", ]; b <- b[b$layer == "toy_two", ]; rownames(a) <- rownames(b) <- NULL
    expect_gt(nrow(a), 0); expect_identical(b, a, label = f)
  }
  # The leads of the other comparison; the rank counts across all leads, so it is left out.
  other <- function(o) { l <- csv_of(o, "05_leads/leads.csv"); l <- l[l$layer == "toy_two", setdiff(names(l), "rank")]; l <- l[order(l$lead_id), ]; rownames(l) <- NULL; l }
  expect_identical(other(guarded), other(clean))
  l <- csv_of(guarded, "05_leads/leads.csv"); expect_equal(sum(l$question == "Q4" & l$layer == "toy_counts"), 1)
  expect_false(any(grepl(REASON, l$caveats[l$layer == "toy_two"], fixed = TRUE)))
})

test_that("every denominator present, or a layer without any: nothing is guarded and the advice is not printed", {
  for (v in c("main", "no_denominator")) {
    x <- run_fixture(v)
    l <- res_csv(x, "05_leads/leads.csv"); expect_false(any(grepl(REASON, l$caveats, fixed = TRUE)), label = v)
    expect_gt(sum(l$question == "Q4"), 1)
    expect_no_match(paste(readLines(file.path(x$o, "report", "compendium_report.md"), warn = FALSE), collapse = "\n"), ADVICE, fixed = TRUE)
  }
})
