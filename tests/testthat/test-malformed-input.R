# Input that is malformed or leaves nothing to compare must end in a plain-language reason (a "not testable" row, or the
# design falling back to per-timepoint analyses with the reason shown), never in an R error. Found by the 2026-12-05
# mutation sweep (engine 7e5dab7, invented bundles, default settings). Written before the code they judge. Invented data only.

DEN <- "layers/toy_counts_denominators.tsv"
DEN_REASON <- "a denominator is missing, zero, negative or not a finite number for a sample in this comparison"
set_den <- function(b, value, sample = "S02_T1") edit(b, DEN, function(x) { x$total_reads[x$sample == sample] <- value; x })
set_group <- function(b, fn) edit(b, META, function(x) { x$group <- fn(x); x })

read_all <- function(b) {
  bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(layers = lc$layers, des = des, cells = design_cells(des))
}
errlog <- function() { o <- tempfile("out"); errors_start(o); o }

# ---- denominators: infinite, negative and text values, in the longitudinal path ------------------------------------

for (value in c("Inf", "-5", "abc")) local({
  value <- value
  test_that(sprintf("denominator '%s': the longitudinal comparison is not testable, nothing is fitted, no R error", value), {
    x <- read_all(set_den(toy("main"), value)); lus <- long_units(x$layers, x$des, x$cells); o <- errlog(); on.exit(errors_stop(), add = TRUE)
    expect_true(long_den_unusable(x$layers[[1]], lus[[1]]$samples))
    testthat::local_mocked_bindings(fit_glmm_nb = function(...) stop("a model was fitted"), long_agreement = function(...) stop("agreement was run"),
                                    describe_lefse = function(...) stop("LEfSe was run"))
    q <- q4_long(lus, x$layers, x$des, NULL)
    expect_null(q$results)
    expect_equal(nrow(q$skipped), 1); expect_identical(q$skipped$reason, DEN_REASON)
  })
})

# ---- denominators: a single-timepoint comparison, and the chance simulation of a method that does not use them ----------

first_unit <- function(x) Filter(function(u) isTRUE(u$testable), contrast_units(x$layers, x$des, x$cells))[[1]]

for (value in c("Inf", "-5", "abc", "", "0")) local({
  value <- value
  test_that(sprintf("denominator '%s': the DESeq2 comparison of one timepoint is skipped with the reason", value), {
    b <- toy("main"); x0 <- read_all(b); u <- first_unit(x0)
    bad <- set_den(b, value, sample = u$level_samples[1]); x <- read_all(bad)
    r <- q4_unit(u, x$layers[[u$layer]], "D01", x$des)
    expect_true(startsWith(r$skip, DEN_REASON)); expect_match(r$skip, u$level_samples[1], fixed = TRUE)
  })

  test_that(sprintf("denominator '%s': the chance simulation of a method that ignores denominators does not crash on it", value), {
    b <- toy("main"); x0 <- read_all(b); u <- first_unit(x0)
    x <- read_all(set_den(b, value, sample = u$level_samples[1]))
    ud <- unit_data(u, x$layers[[u$layer]], x$des); feats <- utils::head(prevalent(ud$m, ud$g), 5)
    r <- chance_failure_rate(ud, feats, FALSE)
    expect_true(is.na(r$rate) || (r$rate >= 0 && r$rate <= 1))
  })
})

# ---- a longitudinal design whose groups cannot be compared falls back to per-timepoint analyses, with the reason ---------

test_that("an unchanged longitudinal design is ready for the mixed models", {
  x <- read_all(toy("main")); expect_null(long_ready(x$des))
})

test_that("a group column with only one level: no longitudinal models, and the reason names the column and the level", {
  x <- read_all(set_group(toy("main"), function(m) ifelse(is.na(m$group) | !nzchar(m$group), m$group, "control")))
  why <- long_ready(x$des)
  expect_type(why, "character"); expect_match(why, "`group`", fixed = TRUE); expect_match(why, "only one level", fixed = TRUE)
  expect_match(why, "control", fixed = TRUE); expect_match(why, "each timepoint is analysed on its own", fixed = TRUE)
})

test_that("a group with a single subject: no longitudinal models, and the reason says how many subjects and the rule", {
  x <- read_all(set_group(toy("main"), function(m) { g <- which(m$group == "treated"); m$group[g[-1]] <- "control"; m$group }))
  why <- long_ready(x$des)
  expect_type(why, "character"); expect_match(why, "`group`", fixed = TRUE); expect_match(why, "treated", fixed = TRUE)
  expect_match(why, "only 1 subject", fixed = TRUE); expect_match(why, "R-MINGRP", fixed = TRUE)
})

# ---- a group that is absent at one timepoint does not give a missing feature list -----------------------------------

test_that("features passing the prevalence rule are listed also when a group has no sample at some timepoint", {
  set.seed(1)
  m <- matrix(rpois(8 * 4, 20), 8, 4, dimnames = list(paste0("s", 1:8), paste0("f", 1:4)))
  g <- factor(c(rep("a", 4), rep("b", 2), "a", "a"), levels = c("a", "b")); time <- factor(c(1, 1, 2, 2, 1, 1, 2, 2))
  expect_equal(table(interaction(g, time))[["b.2"]], 0)   # b has no sample at time 2: an empty cell
  f <- long_prevalent(m, g, time)
  expect_false(anyNA(f)); expect_setequal(f, colnames(m))
})

# ---- two features cannot give a composition distance ----------------------------------------------------------------

test_that("fewer than 3 features with counts: no composition distance is attempted, Q3 says why", {
  b <- edit(toy("spread"), LAYER, function(x) x[x$feature %in% unique(x$feature)[1:2], ]); x <- read_all(b)
  units <- contrast_units(x$layers, x$des, x$cells); o <- errlog(); on.exit(errors_stop(), add = TRUE)
  testthat::local_mocked_bindings(composition_distance = function(m) stop("a distance was computed"))
  q <- q3_composition(units, x$layers, x$des)
  expect_null(q$results)
  expect_true(any(grepl("fewer than 3 features", q$skipped$reason, fixed = TRUE)))
})

test_that("composition_distance: 3 or more features give a distance; fewer give NULL", {
  skip_if_not_installed("vegan")
  m <- matrix(c(10, 20, 30, 5, 15, 25, 40, 12, 9, 22, 31, 17), 4, 3, dimnames = list(paste0("s", 1:4), c("a", "b", "c")))
  expect_s3_class(composition_distance(m), "dist"); expect_null(composition_distance(m[, 1:2]))
})

test_that("composition_distance: a failure of the method is recorded and gives NULL, not an R error", {
  skip_if_not_installed("vegan")
  m <- matrix(c(6, 5, 0, 0, 11, 0, 9, 0, 1, 0, 0, 2, 0, 0, 0, 1, 0, 1), 6, 3)   # robust Aitchison stops on this one: a singular system
  o <- errlog(); on.exit(errors_stop(), add = TRUE)
  expect_error(vegan::vegdist(m, method = "robust.aitchison"))
  expect_null(composition_distance(m))
  e <- utils::read.csv(file.path(o, "provenance", "errors.csv")); expect_equal(nrow(e), 1); expect_match(e$place, "composition distance")
})

# ---- Q7: a set the enrichment method cannot score ---------------------------------------------------------------------
# Found by the sweep (features_many): fgsea gives no p value for a set, the status came out missing (NA) and the lead
# table then stopped on "missing value where TRUE/FALSE needed". A set without a p value is "not_testable", as in Q3 and Q4.

test_that("Q7: a set that fgsea gives no p value for is not testable, and the other sets keep their status", {
  x <- read_all(toy("main")); u <- first_unit(x); L <- x$layers[[u$layer]]; ud <- unit_data(u, L, x$des)
  L$spec$feature_columns <- c(L$spec$feature_columns, pathway = "set")
  fs <- L$features; fs$pathway <- rep(c("setA", "setB", "setC"), length.out = nrow(fs)); L$features <- fs
  lay <- stats::setNames(list(L), u$layer)
  set.seed(3); z <- stats::setNames(stats::rnorm(nrow(fs)), fs$feature)
  fake <- function(sets, stat) data.frame(pathway = names(sets), pval = c(NA, 0.001, 0.9)[seq_along(sets)],
                                                               NES = c(NA, 2, 0.1)[seq_along(sets)], size = lengths(sets), stringsAsFactors = FALSE)
  fake <- local({ f <- fake; function(sets, stat) { d <- f(sets, stat); d$leadingEdge <- lapply(sets, utils::head, 1); d } })
  testthat::local_mocked_bindings(run_fgsea = fake)
  r <- q7_sets(list(list(unit = u, stat = z, ud = ud, feats = fs$feature)), lay)$results
  expect_false(anyNA(r$status))
  expect_identical(r$status[r$feature == "setA"], "not_testable")
  expect_identical(r$status[r$feature == "setB"], "lead")
})
