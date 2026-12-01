# A data set the simulator cannot make (approved 2026-11-30, "Approve option A"): it counts as a failed fit, is logged
# in errors.csv and the run carries on. Written before the code it judges. Invented data only.
# Names are used bare: the installed package's namespace is the test environment.

SPREAD_MSG <- "spread could not be tested (betadisper gave no p-value)"

errlog_sim <- function() { o <- tempfile("out"); errors_start(o); o }
sim_errors <- function(o) { x <- utils::read.csv(file.path(o, "provenance", "errors.csv"), stringsAsFactors = FALSE); x[x$place == "override simulation (MIDASim)", ] }

# The first Q4 comparison of the one-timepoint toy bundle, as calibrate_unit takes it.
calib_input <- function() {
  b <- toy("calib"); bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  units <- contrast_units(lc$layers, des, design_cells(des)); u <- Filter(function(u) u$testable, units)[[1]]
  list(b = b, des = des, units = units, layers = lc$layers, u = u, L = lc$layers[[u$layer]])
}

# Makes MIDASim.modify stop on the calls numbered in `fail` (all calls when "all"); other calls run as normal.
break_modify <- function(fail, env = parent.frame()) {
  real <- MIDASim::MIDASim.modify; n <- 0
  testthat::local_mocked_bindings(MIDASim.modify = function(...) { n <<- n + 1; if (identical(fail, "all") || n %in% fail) stop("forced simulator failure"); real(...) },
                                  .package = "MIDASim", .env = env)
}


# ---- the calibration ------------------------------------------------------------------------------------------

test_that("a forced MIDASim.modify error is caught and logged; with no data set simulated the check reads not run", {
  skip_if_not_installed("MIDASim")
  x <- calib_input(); o <- errlog_sim(); on.exit(errors_stop())
  break_modify("all")
  r <- calibrate_unit(x$u, x$L, c("D01", "D09"), 1L)
  expect_match(r$skipped, "^not run: only 0 of 6 data sets could be simulated")
  expect_match(r$skipped, "R-CALMIN", fixed = TRUE); expect_match(r$skipped, "forced simulator failure", fixed = TRUE)
  e <- sim_errors(o); expect_equal(nrow(e), 6); expect_true(all(grepl("forced simulator failure", e$message)))
  expect_true(all(grepl("simulated data set [1-6]", e$context)))
})

test_that("not run: the default is kept with that caveat, and the report gives the true reason", {
  skip_if_not_installed("MIDASim")
  x <- calib_input(); o <- errlog_sim(); on.exit(errors_stop())
  break_modify("all")
  choices <- data.frame(layer = x$u$layer, question = "Q4", final_id = "D01")
  considered <- data.frame(layer = x$u$layer, id = c("D01", "D09"), eligible = "yes")
  ov <- run_override(x$units, x$layers, choices, considered, x$des, x$b)
  d <- ov$decisions[1, ]
  expect_equal(d$final_id, "D01"); expect_match(d$decision, "^not run: only 0 of 6"); expect_equal(d$datasets, 0)
  expect_match(d$caveat, "forced simulator failure", fixed = TRUE); expect_match(d$caveat, "kept", fixed = TRUE)
  expect_true(is.na(d$mde_log2)); expect_match(d$mde_note, "forced simulator failure", fixed = TRUE)
  s <- override_sentence(d)
  expect_match(s, "could be simulated", fixed = TRUE); expect_match(s, "kept", fixed = TRUE)
  expect_no_match(s, "control group has n", fixed = TRUE)
})

# The whole sentence for each way the simulator can fail, from the decision text the engine itself writes.
override_row <- function() {
  x <- calib_input(); choices <- data.frame(layer = x$u$layer, question = "Q4", final_id = "D01")
  considered <- data.frame(layer = x$u$layer, id = c("D01", "D09"), eligible = "yes")
  run_override(x$units, x$layers, choices, considered, x$des, x$b)$decisions
}

test_that("the report's whole sentence for a simulator that could not be fitted names the simulator", {
  skip_if_not_installed("MIDASim")
  o <- errlog_sim(); on.exit(errors_stop())
  testthat::local_mocked_bindings(MIDASim.setup = function(...) stop("forced simulator setup failure"), .package = "MIDASim")
  d <- override_row()
  expect_equal(nrow(d), 1); expect_equal(d$datasets, 0); expect_equal(d$final_id, "D01")
  expect_identical(d$decision, "not run: the simulator could not be fitted to the reference samples (forced simulator setup failure)")
  s <- override_sentence(d)
  expect_identical(s, paste0("For treated vs control at timepoint T0, block none: the default method could not be checked on simulated data from your controls ",
                             "(the simulator could not be fitted to the reference samples (forced simulator setup failure)). ",
                             "The default was kept on the strength of published benchmarks only."))
  expect_no_match(s, "control group has n", fixed = TRUE)
  x <- utils::read.csv(file.path(o, "provenance", "errors.csv"), stringsAsFactors = FALSE)
  expect_identical(x$message[x$place == "override simulator fit"], "forced simulator setup failure")
})

test_that("the report's whole sentence when no data set can be simulated names the simulator", {
  skip_if_not_installed("MIDASim")
  errlog_sim(); on.exit(errors_stop())
  break_modify("all")
  s <- override_sentence(override_row())
  expect_identical(s, paste0("For treated vs control at timepoint T0, block none: the default method could not be checked on simulated data from your controls ",
                             "(only 0 of 6 data sets could be simulated from the reference samples (at least 6 needed, rule R-CALMIN): forced simulator failure). ",
                             "The default was kept on the strength of published benchmarks only."))
  expect_no_match(s, "control group has n", fixed = TRUE)
})

test_that("the report's sentence for a small control group is the one it was", {
  d <- data.frame(contrast = "b vs a", timepoint = "all", block = "all", datasets = 0, n_reference = 3, default_ok_fits = NA, fits_needed = NA,
                  decision = "not run: reference group n = 3, fewer than 10 (rule R-MINSIM)")
  expect_equal(override_sentence(d), "For b vs a at timepoint all, block all: the default method could not be checked on simulated data from your controls, because the control group has n = 3 (fewer than 10). The default was kept on the strength of published benchmarks only.")
})

test_that("R-CALMIN counts the failures: 9 of 10 data sets is enough, 8 of 10 is not", {
  skip_if_not_installed("MIDASim")
  x <- calib_input(); o <- errlog_sim(); on.exit(errors_stop())
  old <- options(seqcompendium.simrep = 10); on.exit(options(old), add = TRUE)
  local({ break_modify(3)
    r <- calibrate_unit(x$u, x$L, c("D01", "D09"), 1L)
    expect_null(r$skipped); expect_equal(r$summary$datasets, c(10, 10)); expect_true(all(r$summary$failed_fits >= 1))
    f <- r$per_rep[r$per_rep$rep == 3, ]; expect_true(all(f$fit == "failed" & is.na(f$calls))) })
  expect_equal(nrow(sim_errors(o)), 1)
  local({ break_modify(c(3, 7))
    r <- calibrate_unit(x$u, x$L, c("D01", "D09"), 1L)
    expect_match(r$skipped, "^not run: only 8 of 10 data sets could be simulated"); expect_match(r$skipped, "at least 9", fixed = TRUE) })
})

test_that("any other error still stops the run", {
  skip_if_not_installed("MIDASim")
  x <- calib_input()
  testthat::local_mocked_bindings(prevalent = function(...) stop("an error elsewhere"))
  expect_error(calibrate_unit(x$u, x$L, c("D01", "D09"), 1L), "an error elsewhere")
})

test_that("an error in simulate_unit outside the two simulator calls still stops", {
  fit <- list(ref = matrix(5, 5, 4, dimnames = list(NULL, paste0("f", 1:4))), midas = NULL)
  expect_error(simulate_unit(fit, rep(0.25, 4), numeric(0), NULL, 3, 3, FALSE, seed = 1))
})

# ---- the minimum detectable effect ----------------------------------------------------------------------------

# One calibrated comparison to take the minimum effect from; the simulator is broken only afterwards.
mde_case <- function(fail) {
  x <- calib_input(); r <- calibrate_unit(x$u, x$L, "D09", 1L)
  o <- errlog_sim(); on.exit(errors_stop())
  break_modify(fail)
  list(md = mde_unit(r$sim, "D09", 1L), errors = sim_errors(o))
}
# With R-SIMREP = 6 there are 3 draws for each of 5 fold changes, in fold-change order.

test_that("minimum effect: with no failed draw the note does not mention simulation failures", {
  skip_if_not_installed("MIDASim")
  y <- mde_case(integer(0))
  expect_no_match(y$md$note, "could not be simulated", fixed = TRUE); expect_equal(nrow(y$errors), 0)
})

test_that("minimum effect: one failed draw of three is counted in the note and logged", {
  skip_if_not_installed("MIDASim")
  y <- mde_case(14)
  expect_match(y$md$note, "1 of 15 data sets could not be simulated", fixed = TRUE)
  expect_no_match(y$md$note, "fewer than half", fixed = TRUE)
  expect_equal(nrow(y$errors), 1); expect_match(y$errors$context, "minimum detectable effect", fixed = TRUE)
})

test_that("minimum effect: two failed draws of three for one fold change gives no minimum detectable effect", {
  skip_if_not_installed("MIDASim")
  y <- mde_case(c(13, 14))
  expect_true(is.na(y$md$mde))
  expect_match(y$md$note, "not available: fewer than half", fixed = TRUE)
  expect_match(y$md$note, "2 of 15", fixed = TRUE); expect_match(y$md$note, "no published source", fixed = TRUE)
  expect_equal(nrow(y$errors), 2)
})

test_that("minimum effect: exactly half the draws is enough", {
  skip_if_not_installed("MIDASim")
  old <- options(seqcompendium.simrep = 8); on.exit(options(old))
  y <- mde_case(c(19, 20))   # 4 draws per fold change; 2 of the last one's 4 fail
  expect_no_match(y$md$note, "fewer than half", fixed = TRUE)
  expect_match(y$md$note, "2 of 20 data sets could not be simulated", fixed = TRUE)
})

# ---- spread that cannot be tested, and one axis ---------------------------------------------------------------

# Every sample of a group has the same counts; the two groups differ.
between_only <- function() {
  b <- toy("calib"); md <- rd(file.path(b, META)); treated <- md$sample[md$group == "treated"]
  edit(b, LAYER, function(x) { k <- as.integer(factor(x$feature)); x$value <- as.character(ifelse(x$sample %in% treated, 5 + 7 * (31 - k), 5 + 7 * k)); x })
}
q3_input <- function(b) {
  bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(units = contrast_units(lc$layers, des, design_cells(des)), layers = lc$layers, des = des)
}

test_that("no betadisper p-value: the Q3 row says spread could not be tested, and PERMANOVA stays primary", {
  b <- edit(toy("calib"), LAYER, function(x) { x$value <- as.character(5 + 7 * as.integer(factor(x$feature))); x })
  x <- q3_input(b); r <- suppressWarnings(q3_composition(x$units, x$layers, x$des))$results
  expect_true(is.na(r$betadisper_p)); expect_match(r$caveat, SPREAD_MSG, fixed = TRUE); expect_identical(r$primary, "B06 PERMANOVA")
  y <- q3_input(toy("calib")); s <- suppressWarnings(q3_composition(y$units, y$layers, y$des))$results
  expect_no_match(s$caveat, "spread could not be tested", fixed = TRUE)
})

test_that("one axis only: the picture is skipped with its reason", {
  real <- stats::cmdscale
  testthat::local_mocked_bindings(cmdscale = function(d, k = 2, eig = FALSE, ...) { x <- real(d, k = k, eig = eig, ...); x$points <- x$points[, 1, drop = FALSE]; x }, .package = "stats")
  y <- q3_input(toy("calib")); r <- suppressWarnings(q3_composition(y$units, y$layers, y$des))
  expect_null(r$ordination)
  expect_match(r$results$caveat, "Q3 ordination (picture) skipped: the distances between these samples give fewer than the two axes it needs", fixed = TRUE)
})

test_that("a whole run on samples identical within groups but different between finishes, and says what it could not do", {
  b <- between_only(); o <- out_dir()
  suppressMessages(suppressWarnings(run_compendium(b, o)))
  q3 <- utils::read.csv(file.path(o, "03_results", "Q3_composition", "results.csv"), stringsAsFactors = FALSE)
  # Two groups of identical samples can give one axis, or a second axis made of rounding noise (the tolerance is a
  # separate later change): either the picture is drawn or the row says why not.
  drawn <- file.exists(file.path(o, "03_results", "Q3_composition", "ordination.csv"))
  expect_true(drawn != any(grepl("Q3 ordination (picture) skipped", q3$caveat, fixed = TRUE)))
  ov <- utils::read.csv(file.path(o, "02_method_choice", "override.csv"), stringsAsFactors = FALSE)
  expect_equal(nrow(ov), 1)
  if (startsWith(ov$decision, "not run")) { expect_equal(ov$final_id, ov$default_id); expect_gt(nrow(sim_errors(o)), 0) }
  expect_true(file.exists(file.path(o, "report", "compendium_report.md")))
})
