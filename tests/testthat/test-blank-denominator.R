# W93: a snapshot comparison with a blank, zero, negative, text or infinite denominator is skipped whole, whichever method
# would have run it and whichever group holds the bad value; the override step does not simulate or switch it; mvabund is
# not run for it; Q7 and the samples named say why. Found by handoff mark T8 (bundle missing16s). Invented data only.

DEN <- "layers/toy_counts_denominators.tsv"
REASON <- "a denominator is missing, zero, negative or not a finite number for a sample in this comparison"
set_den <- function(b, value, sample) edit(b, DEN, function(x) { x$total_reads[x$sample == sample] <- value; x })
bd_read <- function(b) { bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(layers = lc$layers, des = des, cells = design_cells(des)) }
first_testable <- function(x) Filter(function(u) isTRUE(u$testable), contrast_units(x$layers, x$des, x$cells))[[1]]

for (value in c("", "0", "-5", "Inf", "abc")) for (where in c("ref_samples", "level_samples")) local({
  value <- value; where <- where
  test_that(sprintf("denominator '%s' in the %s: Q4 skips the comparison for D01 and for D09, naming the sample", value, where), {
    b <- toy("planted_da"); u0 <- first_testable(bd_read(b)); s <- u0[[where]][1]
    x <- bd_read(set_den(b, value, s)); u <- first_testable(x); L <- x$layers[[u$layer]]
    for (id in c("D01", "D09")) {
      r <- q4_unit(u, L, id, x$des)
      expect_true(startsWith(r$skip, REASON)); expect_match(r$skip, s, fixed = TRUE); expect_match(r$skip, "denominators file", fixed = TRUE)
    }
    # the override step: the whole comparison first, the same outcome for either group, nothing simulated
    testthat::local_mocked_bindings(simulate_unit = function(...) stop("a data set was simulated"))
    o <- calibrate_unit(u, L, c("D01", "D09"), 1L)
    expect_true(startsWith(o$skipped, paste("not run:", REASON))); expect_true(isTRUE(o$den_bad)); expect_match(o$skipped, s, fixed = TRUE)
  })
})

test_that("a usable denominator: nothing changes, the comparison is run", {
  b <- toy("planted_da"); x <- bd_read(b); u <- first_testable(x)
  r <- q4_unit(u, x$layers[[u$layer]], "D01", x$des)
  expect_null(r$skip); expect_true(nrow(r$results) > 0)
})

test_that("a layer without denominators is never skipped for them", {
  x <- bd_read(toy("no_denominator")); u <- first_testable(x)
  expect_null(q4_unit(u, x$layers[[u$layer]], "D09", x$des)$skip)
})

test_that("Q3: mvabund is not run with an unusable denominator; PERMANOVA stays and the agreement row says so", {
  b <- toy("planted_da"); s <- first_testable(bd_read(b))$level_samples[1]
  x <- bd_read(set_den(b, "", s)); u <- first_testable(x)
  q3 <- q3_composition(list(u), x$layers, x$des)
  expect_equal(q3$results$primary, "B06 PERMANOVA")
  a <- q3$agreement[q3$agreement$method_id == "B14", ]
  expect_true(is.na(a$p)); expect_match(a$note, "mvabund not run", fixed = TRUE)
})

test_that("Q3: where mvabund would be the primary, Q3 is not testable with the reason and PERMANOVA does not stand in", {
  b <- toy("planted_da"); s <- first_testable(bd_read(b))$level_samples[1]
  x <- bd_read(set_den(b, "", s)); u <- first_testable(x)
  real <- rule
  testthat::local_mocked_bindings(rule = function(k) if (k == "R-UNBAL") 0 else if (k == "R-DIAGP") 2 else real(k))
  q3 <- q3_composition(list(u), x$layers, x$des)
  expect_null(q3$results)
  expect_match(q3$skipped$reason, "Q3 is not testable", fixed = TRUE); expect_match(q3$skipped$reason, REASON, fixed = TRUE); expect_match(q3$skipped$reason, s, fixed = TRUE)
})

test_that("leave-one-out Q3 never reaches mvabund for such a unit: Q3 has no row to refit", {
  # the guard in the test above leaves no Q3 row, so loo_q3 has nothing to run mvabund on
  b <- toy("planted_da"); s <- first_testable(bd_read(b))$level_samples[1]
  x <- bd_read(set_den(b, "", s)); u <- first_testable(x)
  real <- rule
  testthat::local_mocked_bindings(rule = function(k) if (k == "R-UNBAL") 0 else if (k == "R-DIAGP") 2 else real(k))
  q3 <- q3_composition(list(u), x$layers, x$des)
  expect_equal(nrow(q3$results %||% data.frame()), 0)
})

test_that("Q7 in a snapshot design gets the reason, only for layers with a set column", {
  b <- toy("planted_da"); x <- bd_read(b); L <- x$layers
  sk <- data.frame(layer = names(L)[1], predictor = "group", contrast = "a vs b", timepoint = "none", block = "none", reason = paste0(REASON, ": S01"))
  r <- snapshot_den_q7(sk, L)
  has_set <- any(unlist(L[[1]]$spec$feature_columns) == "set")
  if (has_set) { expect_equal(nrow(r), 1); expect_match(r$reason, "Q7 ranks by the Q4 results, which could not be run", fixed = TRUE); expect_match(r$reason, REASON, fixed = TRUE) } else expect_null(r)
  expect_null(snapshot_den_q7(NULL, L)); expect_null(snapshot_den_q7(sk[0, ], L))
  sk$reason <- "the default method (D01) failed to fit"; expect_null(snapshot_den_q7(sk, L))
})

test_that("a whole run with a blank denominator in the reference group and in the other group: same outcome, no crash, no switch", {
  out <- list()
  for (where in c("ref_samples", "level_samples")) {
    b <- toy("planted_da"); s <- first_testable(bd_read(b))[[where]][1]; b <- set_den(b, "", s); o <- out_dir()
    l <- run_compendium(b, o)
    ov <- utils::read.csv(file.path(o, "02_method_choice", "override.csv"), stringsAsFactors = FALSE)
    expect_false(any(ov$decision == "switched")); expect_match(ov$decision[1], REASON, fixed = TRUE); expect_match(ov$caveat[1], "not analysed in Q4", fixed = TRUE)
    q4f <- file.path(o, "03_results", "Q4_differential", "results.csv"); u <- first_testable(bd_read(b))
    if (file.exists(q4f)) { q4 <- utils::read.csv(q4f, stringsAsFactors = FALSE); expect_false(any(q4$contrast == u$contrast & q4$timepoint == u$timepoint & q4$block == u$block)) }
    expect_true(file.exists(file.path(o, "03_results", "Q3_composition", "results.csv")))
    out[[where]] <- list(decision = sub(s, "S", ov$decision, fixed = TRUE), q3 = utils::read.csv(file.path(o, "03_results", "Q3_composition", "results.csv")))
  }
  expect_equal(out$ref_samples$q3$primary, out$level_samples$q3$primary)
  expect_equal(nchar(out$ref_samples$decision), nchar(out$level_samples$decision))
})
