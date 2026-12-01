# Q3 on samples with identical make-up (approved 2026-11-29: skip the Q3 ordination with a clear message and carry
# on). Written before the code it judges. Invented data only.

SKIP_MSG <- "Q3 ordination (picture) skipped: every distance between these samples is zero"

# Every sample (or only those matching `which`) gets the same counts, feature by feature.
make_identical <- function(b, which = ".") edit(b, LAYER, function(x) {
  k <- grepl(which, x$sample); x$value[k] <- as.character(5 + 7 * as.integer(factor(x$feature))[k]); x })

q3_units <- function(b) {
  bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(units = contrast_units(lc$layers, des, design_cells(des)), layers = lc$layers, des = des)
}

q3_on <- function(x) suppressWarnings(q3_composition(x$units, x$layers, x$des))

test_that("identical samples, equal groups: Q3 carries on, with no ordination and the reason on the row", {
  r <- q3_on(q3_units(make_identical(toy("calib"))))
  expect_equal(nrow(r$results), 1)
  expect_identical(r$results$status, "not_testable")
  expect_true(is.na(r$results$p))
  expect_match(r$results$caveat, SKIP_MSG, fixed = TRUE)
  expect_null(r$ordination)
})

test_that("identical samples, unequal groups: spread cannot be tested, PERMANOVA stays primary, Q3 carries on", {
  x <- q3_units(make_identical(toy("calib")))
  for (i in seq_along(x$units)) x$units[[i]]$level_samples <- utils::head(x$units[[i]]$level_samples, 3)
  r <- q3_on(x)
  expect_identical(r$results$primary, "B06 PERMANOVA")
  expect_identical(r$results$method_role, "default")
  expect_true(r$results$unbalanced)
  expect_true(is.na(r$results$spread_differs))
  expect_identical(r$results$status, "not_testable")
  expect_match(r$results$caveat, SKIP_MSG, fixed = TRUE)
})

test_that("one timepoint identical: only its ordination is skipped; the other is drawn and its row is unchanged", {
  r <- q3_on(q3_units(make_identical(toy("main"), "_T0$")))
  expect_setequal(r$results$timepoint, c("T0", "T1"))
  expect_setequal(unique(r$ordination$timepoint), "T1")
  expect_match(r$results$caveat[r$results$timepoint == "T0"], SKIP_MSG, fixed = TRUE)
  expect_no_match(r$results$caveat[r$results$timepoint == "T1"], "ordination", fixed = TRUE)
})

test_that("a whole run on identical samples finishes and says the picture was skipped", {
  b <- make_identical(toy("calib")); o <- out_dir()
  suppressMessages(suppressWarnings(run_compendium(b, o)))
  expect_true(file.exists(file.path(o, "03_results", "Q3_composition", "results.csv")))
  expect_false(file.exists(file.path(o, "03_results", "Q3_composition", "ordination.csv")))
  l <- utils::read.csv(file.path(o, "05_leads", "leads.csv"), stringsAsFactors = FALSE)
  expect_match(paste(l$caveats[l$question == "Q3"], collapse = " "), SKIP_MSG, fixed = TRUE)
  expect_false(any(l$status[l$question == "Q3"] == "lead"))
  report <- file.path(o, "report", "compendium_report.md")
  expect_true(file.exists(report))
  expect_match(paste(readLines(report, warn = FALSE), collapse = "\n"), SKIP_MSG, fixed = TRUE)
  idx <- list.files(file.path(o, "figures"))
  expect_false(any(grepl("^Q3_pcoa", idx)))
})
