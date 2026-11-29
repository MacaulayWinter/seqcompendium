# Keeping each run's evidence (the harness change approved 2026-11-29): for every grid run through the engine,
# the listed outputs and the generator's truth are kept as results/keep/<name>.tar.gz. Written before the code.
# Run from the repository root:  Rscript -e 'testthat::test_dir("validation/tests")'
here <- if (dir.exists("validation/R")) "validation/R" else "../R"
if (file.exists(file.path(here, "keep.R"))) source(file.path(here, "keep.R"))

# The approved list, written out here so that a change to the code's list fails this test.
APPROVED_FILES <- c("05_leads/leads.csv", "02_method_choice/override.csv", "02_method_choice/simulation/calibration.csv",
                    "02_method_choice/simulation/per_dataset.csv", "01_profile/prevalence_screen_decision.csv",
                    "01_profile/prevalence_screen_removed.csv", "03_results/Q0_contaminants/results.csv")
APPROVED_DIRS <- c("04_agreement", "provenance")

fake_output <- function(files) {
  o <- tempfile("out")
  for (f in files) { dir.create(dirname(file.path(o, f)), recursive = TRUE, showWarnings = FALSE); writeLines(paste("content of", f), file.path(o, f)) }
  o
}
listing <- function(a) sort(grep("/$", utils::untar(a, list = TRUE, tar = "internal"), invert = TRUE, value = TRUE))
TRUTH <- list(scenario = "invented", planted = c("taxon001", "taxon002"))

test_that("K1: exactly the approved files and the truth are kept, with their contents", {
  extra <- c("report/compendium_report.md", "03_results/Q4_differential/results.csv", "figures/f.pdf", "00_input_check/controls.csv")
  kept <- c(APPROVED_FILES, "04_agreement/Q4.csv", "04_agreement/Q4_describe_only.csv", "provenance/engine.yaml", "provenance/errors.csv", "provenance/step_timings.tsv")
  o <- fake_output(c(kept, extra)); d <- tempfile("keep")
  a <- keep_run(o, TRUTH, d, "s001_k001")
  expect_equal(normalizePath(a), normalizePath(file.path(d, "s001_k001.tar.gz")))
  expect_equal(listing(a), sort(file.path("s001_k001", c(kept, "truth.yaml"))))
  x <- tempfile(); utils::untar(a, exdir = x, tar = "internal")
  for (f in kept) expect_identical(readLines(file.path(x, "s001_k001", f)), paste("content of", f), info = f)
  expect_equal(yaml::read_yaml(file.path(x, "s001_k001", "truth.yaml"))$planted, TRUTH$planted)
  expect_equal(list.files(d), "s001_k001.tar.gz")        # no partial file left behind
})

test_that("K2: files a run did not write are skipped; a run that wrote nothing still keeps its truth", {
  d <- tempfile("keep")
  a <- keep_run(fake_output(c("05_leads/leads.csv", "provenance/engine.yaml")), TRUTH, d, "s002_k001")
  expect_equal(listing(a), sort(file.path("s002_k001", c("05_leads/leads.csv", "provenance/engine.yaml", "truth.yaml"))))
  b <- keep_run(tempfile("never_written"), TRUTH, d, "s002_k002")
  expect_equal(listing(b), "s002_k002/truth.yaml")
})

test_that("K3: a second attempt replaces the archive; the working directory is not changed", {
  d <- tempfile("keep"); here0 <- getwd()
  keep_run(fake_output("05_leads/leads.csv"), TRUTH, d, "s003_k001")
  a <- keep_run(fake_output("provenance/engine.yaml"), TRUTH, d, "s003_k001")
  expect_equal(listing(a), sort(file.path("s003_k001", c("provenance/engine.yaml", "truth.yaml"))))
  expect_identical(getwd(), here0)
})

test_that("K4: a relative keep folder works", {
  w <- tempfile("w"); dir.create(w); o <- fake_output("05_leads/leads.csv")
  old <- setwd(w); on.exit(setwd(old))
  a <- keep_run(o, TRUTH, "results/keep", "s004_k001")
  expect_true(file.exists(file.path(w, "results", "keep", "s004_k001.tar.gz")))
})

test_that("K5: if the archive cannot be written, it stops loudly and leaves no archive", {
  f <- tempfile("not_a_folder"); writeLines("x", f)
  expect_error(suppressWarnings(keep_run(fake_output("05_leads/leads.csv"), TRUTH, f, "s005_k001")), "evidence")
})

test_that("K6: run.R keeps the evidence outside the engine's error catch, before the work folder is deleted, and before the row file is written", {
  r <- readLines(file.path(here, "..", "run.R"))
  at <- function(p) { i <- grep(p, r, fixed = TRUE); expect_length(i, 1); i }
  engine <- at("err <- tryCatch({"); keep <- at("keep_run(o, truth,"); gone <- at("unlink(work, recursive = TRUE)"); rows <- at("utils::write.csv(rows, f")
  expect_true(engine < keep && keep < gone && gone < rows)
  expect_false(grepl("tryCatch|try\\(", r[keep]))
  expect_true(any(grepl("keep.R", r, fixed = TRUE)))
  expect_true(any(grepl("_fresh", r[keep:(keep + 1)], fixed = TRUE)))   # fresh and ordinary runs share a results folder
})

test_that("K7: end to end with the real engine, where it is installed", {
  skip_if_not_installed("seqcompendium"); skip_if_not_installed("MIDASim")
  for (f in c("scenarios.R", "simulate.R", "templates.R")) source(file.path(here, f))
  set.seed(1); mu <- exp(stats::rnorm(80, 3, 1.4))
  m <- t(vapply(1:40, function(i) stats::rnbinom(80, mu = mu * stats::runif(1, 0.5, 2), size = 0.8), numeric(80)))
  dimnames(m) <- list(sprintf("t%02d", 1:40), sprintf("taxon%03d", 1:80))
  tdir <- tempfile("templates"); dir.create(tdir); rdir <- tempfile("results")
  sc <- scenarios(); x <- sc[sc$mark == "V-E1", ][1, ]
  saveRDS(fit_template(m, reads = stats::setNames(rowSums(m) * 3, rownames(m))), file.path(tdir, paste0(x$template, ".fit.rds")))
  status <- system2(file.path(R.home("bin"), "Rscript"), c(shQuote(normalizePath(file.path(here, "..", "run.R"))), x$scenario, 1, 1, shQuote(tdir), shQuote(rdir)))
  expect_equal(status, 0)
  a <- file.path(rdir, "keep", sprintf("s%03d_k001.tar.gz", x$scenario))
  expect_true(file.exists(a))
  got <- listing(a)
  expect_true(all(file.path(sprintf("s%03d_k001", x$scenario), c("05_leads/leads.csv", "provenance/engine.yaml", "truth.yaml")) %in% got))
  expect_equal(nrow(utils::read.csv(list.files(file.path(rdir, "rows"), full.names = TRUE))), 1)
})
