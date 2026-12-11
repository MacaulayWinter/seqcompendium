# A one-sample group in one predictor makes every Q4 method ineligible for the whole layer (R-MINGRP, smallest group),
# while comparisons of another predictor are still testable. Q4 then reads not run, with the reason, and the run goes on.
# Written before the fix. Invented data only. Names are used bare: the installed package's namespace is the test environment.

one_treated <- function() edit(toy("adjust"), META, function(x) { x$group[which(x$group == "treated")[-1]] <- "control"; x })

one_treated_input <- function() {
  b <- one_treated(); bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  units <- contrast_units(lc$layers, des, design_cells(des)); nm <- names(lc$layers)[1]
  considered <- filter_catalogue(nm, lc$layers[[nm]], des)
  list(b = b, des = des, units = units, layers = lc$layers, considered = considered, choices = choose_methods(nm, lc$layers[[nm]], considered))
}

test_that("the case is as described: the diet comparison is testable and the Q4 default is not eligible", {
  x <- one_treated_input()
  expect_true(any(vapply(x$units, function(u) u$predictor == "diet" && u$testable, TRUE)))
  expect_false(any(vapply(x$units, function(u) u$predictor == "group" && u$testable, TRUE)))
  expect_true(is.na(x$choices$final_id[x$choices$question == "Q4"]))
  expect_equal(x$choices$override[x$choices$question == "Q4"], "not run: the default method is not eligible")
})

test_that("the override check is not run, and does not stop, when the Q4 default is not eligible", {
  x <- one_treated_input()
  ov <- run_override(x$units, x$layers, x$choices, x$considered, x$des, x$b)
  expect_null(ov$decisions); expect_null(ov$calibration); expect_null(ov$per_rep)
})

test_that("Q4 lists the comparison as skipped with the eligibility reason, and does not stop", {
  x <- one_treated_input()
  q4 <- q4_abundance(x$units, x$layers, x$choices, NULL, x$des, considered = x$considered)
  expect_null(q4$results); expect_length(q4$for_q7, 0)
  r <- q4$skipped$reason[q4$skipped$predictor == "diet"]
  expect_match(r, "(D01) is not eligible for this layer: smallest group is 1, below 3 (rule R-MINGRP)", fixed = TRUE)
})

test_that("a whole run with a one-sample group finishes and says why Q4 was not run", {
  skip_if_not_installed("MIDASim"); skip_if_not_installed("limma"); skip_if_not_installed("iNEXT")
  o <- out_dir()
  suppressWarnings(suppressMessages(run_compendium(one_treated(), o)))
  expect_true(file.exists(file.path(o, "05_leads", "leads.csv")))
  expect_false(file.exists(file.path(o, "02_method_choice", "override.csv")))
  r <- paste(readLines(file.path(o, "report", "compendium_report.md")), collapse = "\n")
  expect_match(r, "is not eligible for this layer", fixed = TRUE)
})
