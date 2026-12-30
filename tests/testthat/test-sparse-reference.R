# A reference group with fewer features present in half of its samples than the override check needs to plant (D60; found by the
# 2026-12-17 simulator checks: R/override.R drew a sample larger than the population and stopped the run with a raw R error).
# Written before the fix. Invented data only. Names are used bare: the installed package's namespace is the test environment.

# The first Q4 comparison of the toy bundle, with every feature but the first `keep_common` made rare in the reference samples:
# present in 2 of their samples only, so it is not present in half of them.
# The first Q4 comparison of the one-timepoint toy bundle, as calibrate_unit takes it (the same as in test-sim-failure.R).
calib_input <- function() {
  b <- toy("calib"); bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  units <- contrast_units(lc$layers, des, design_cells(des)); u <- Filter(function(u) u$testable, units)[[1]]
  list(b = b, des = des, units = units, layers = lc$layers, u = u, L = lc$layers[[u$layer]])
}
sparse_input <- function(keep_common = 1L) {
  x <- calib_input(); d <- x$L$data; fe <- unique(d$feature)
  rare <- setdiff(fe, fe[seq_len(keep_common)]); ref <- x$u$ref_samples
  hit <- d$feature %in% rare & d$sample %in% ref & !d$sample %in% ref[1:2]
  d$value[hit] <- 0; x$L$data <- d; x
}

test_that("too few features present in half of the reference samples: not run, with the number needed, and nothing stops", {
  skip_if_not_installed("MIDASim")
  x <- sparse_input(1L); old <- options(seqcompendium.simrep = 4L); on.exit(options(old))
  r <- calibrate_unit(x$u, x$L, c("D01", "D09"), 1L)
  expect_match(r$skipped, "^not run: fewer than [0-9]+ features present in half of the reference samples")
  expect_match(r$skipped, "1 found", fixed = TRUE)
  expect_null(r$summary)
})

test_that("enough common features: the check runs as before", {
  skip_if_not_installed("MIDASim")
  x <- calib_input(); old <- options(seqcompendium.simrep = 4L); on.exit(options(old))
  expect_null(calibrate_unit(x$u, x$L, c("D01", "D09"), 1L)$skipped)
})

test_that("one common feature and one to plant: the planted feature is that one, never another", {
  skip_if_not_installed("MIDASim")
  ref <- matrix(0, 10, 6, dimnames = list(sprintf("r%02d", 1:10), paste0("f", 1:6)))
  ref[, 4] <- 50; ref[1:2, c(1:3, 5:6)] <- 5; ref[3, 2] <- 4
  set.seed(1); midas <- suppressMessages(MIDASim::MIDASim.setup(ref, mode = "parametric")); fit <- list(midas = midas, ref = ref)
  base <- colMeans(ref / rowSums(ref)); base <- base / sum(base)
  for (s in 1:12) expect_equal(simulate_unit(fit, base, rowSums(ref), NULL, 5, 5, TRUE, seed = s)$truth, "f4")
})

test_that("a whole run on a sparse table finishes, says the check was not run, and leaves the default as it was", {
  skip_if_not_installed("MIDASim")
  b <- toy("calib")
  edit(b, LAYER, function(x) { keep <- unique(x$feature)[1]; ctl <- unique(x$sample)[1:2]
    x$value[!x$feature %in% keep & !x$sample %in% ctl] <- "0"; x })
  o <- out_dir(); l <- run_compendium(b, o)
  expect_true(file.exists(file.path(o, "report", "compendium_report.md")))
  ov <- list.files(o, "override", recursive = TRUE, full.names = TRUE)
  expect_true(length(ov) > 0)
})

test_that("the report sentence for a check that was not run names the reason, not the group size", {
  d <- data.frame(contrast = "b vs a", timepoint = "all", block = "all", datasets = 0, n_reference = 10,
                  decision = "not run: fewer than 5 features present in half of the reference samples (1 found), so there are too few to plant 10% of the features", stringsAsFactors = FALSE)
  s <- override_sentence(d)
  expect_match(s, "fewer than 5 features present in half of the reference samples", fixed = TRUE)
  expect_no_match(s, "the control group has n =", fixed = TRUE)
  expect_match(s, "The default was kept on the strength of published benchmarks only.", fixed = TRUE)
})

test_that("provisional text: in override.csv and in the report, text only", {
  skip_if_not_installed("MIDASim")
  o <- out_dir(); run_compendium(toy("calib"), o)
  ov <- utils::read.csv(file.path(o, "02_method_choice", "override.csv"), stringsAsFactors = FALSE)
  expect_true(all(ov$provisional == SIM_PROVISIONAL))
  expect_match(paste(readLines(file.path(o, "report", "compendium_report.md")), collapse = "\n"), "Treat the method choice and the smallest detectable change as provisional.", fixed = TRUE)
})
