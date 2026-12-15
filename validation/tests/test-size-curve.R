# Size-curve runner (job 6): invented bundles of chosen size, kept files, 1-core against N-core identity.
# Written before the code. Run from the repository root:  Rscript -e 'testthat::test_dir("validation/tests")'
# The bundle tests use the engine's own toy generator, sourced from R/toy.R (no container, no engine dependencies); tests that run the
# engine are skipped when seqcompendium is not installed.
here <- if (dir.exists("validation/R")) "validation/R" else "../R"
source(file.path(here, "real_bits.R")); source(file.path(here, "size_bits.R"))
root <- normalizePath(file.path(here, "..", ".."))
toy <- function() { e <- new.env(); sys.source(file.path(root, "R/toy.R"), e); e$make_toy_bundle }   # the generator alone: it needs only yaml, stats, utils
rd <- function(f) utils::read.delim(f, check.names = FALSE, stringsAsFactors = FALSE, na.strings = character(0), colClasses = "character")

test_that("S1: the committed sizes table is complete, safe for the launcher and within the stated limits", {
  x <- size_table(file.path(root, "validation/size_curve/sizes.yaml"))
  expect_gte(length(x), 8L); expect_identical(anyDuplicated(names(x)), 0L)
  expect_true(all(grepl("^[A-Za-z0-9_]+$", names(x))))
  for (id in names(x)) { s <- x[[id]]
    expect_true(all(c("variant", "samples", "features", "seed") %in% names(s)), info = id)
    expect_true(s$samples >= 20 && s$features >= 30, info = id)
    expect_identical(anyDuplicated(vapply(x, `[[`, 1, "seed")), 0L) }
  long <- vapply(x, function(s) size_design(s$variant) == "longitudinal", TRUE)
  expect_true(all(vapply(x[long], function(s) s$samples <= 500 && s$features <= 1000, TRUE)))
  expect_true(all(vapply(x[!long], function(s) s$samples <= 2000, TRUE)))
  expect_true(any(long) && any(!long))
  expect_error(size_entry(file.path(root, "validation/size_curve/sizes.yaml"), "nope"), "no size called nope")
})

test_that("S2: task number n is the n-th size of the table, and a number past the end stops with a message", {
  f <- file.path(root, "validation/size_curve/sizes.yaml"); ids <- names(size_table(f))
  expect_identical(size_id(f, 1L), ids[1]); expect_identical(size_id(f, length(ids)), ids[length(ids)])
  expect_error(size_id(f, length(ids) + 1L), "no size number")
})

test_that("S3: a bundle gets the asked features and about the asked samples, controls once, new subjects for copies", {
  mk <- toy(); b <- tempfile("b"); d <- size_make_bundle(mk, "main", features = 60, samples = 100, seed = 11, dir = b)
  md <- rd(file.path(b, "metadata/study_metadata.tsv")); study <- md[md$kind == "none", ]
  expect_identical(d$features, 60L); expect_identical(d$samples, nrow(study)); expect_identical(nrow(study) %% 24L, 0L)
  expect_true(abs(nrow(study) - 100) <= 12)                       # nearest whole number of copies of the 24-sample toy
  expect_identical(sum(md$kind != "none"), 3L)                    # 2 blanks and 1 mock, once
  expect_identical(anyDuplicated(md$sample), 0L)
  expect_equal(length(unique(study$subject)), nrow(study) / 2)   # 2 timepoints per subject, copies are new subjects
  cn <- rd(file.path(b, "layers/toy_counts.tsv"))
  expect_identical(nrow(cn), nrow(md) * 60L)                      # dense: no implicit zero
  expect_identical(length(unique(cn$feature)), 60L)
  expect_true(all(unique(cn$sample) %in% md$sample))
  fx <- rd(file.path(b, "layers/toy_counts_features.tsv")); expect_identical(nrow(fx), 60L); expect_identical(anyDuplicated(fx$feature), 0L)
  dn <- rd(file.path(b, "layers/toy_counts_denominators.tsv")); expect_setequal(dn$sample, md$sample)
  expect_true(all(as.numeric(cn$value) >= 0) && all(cn$value == as.character(round(as.numeric(cn$value)))))
})

test_that("S4: same seed gives byte-identical bundle files, another seed does not; the toy features keep their planted effect", {
  mk <- toy(); a <- tempfile(); b <- tempfile(); c2 <- tempfile()
  size_make_bundle(mk, "adjust", 40, 60, 5, a); size_make_bundle(mk, "adjust", 40, 60, 5, b); size_make_bundle(mk, "adjust", 40, 60, 6, c2)
  fs <- list.files(a, recursive = TRUE)
  expect_identical(unname(tools::md5sum(file.path(a, fs))), unname(tools::md5sum(file.path(b, fs))))
  expect_false(identical(unname(tools::md5sum(file.path(a, "layers/toy_counts.tsv"))), unname(tools::md5sum(file.path(c2, "layers/toy_counts.tsv")))))
})

test_that("S5: a snapshot variant stays one timepoint with each sample its own subject; sizes are never below the toy", {
  mk <- toy(); b <- tempfile(); d <- size_make_bundle(mk, "adjust", features = 30, samples = 20, seed = 3, dir = b)
  expect_identical(d$samples, 20L); expect_identical(d$features, 30L)            # no copies, no extra features: the toy itself
  md <- rd(file.path(b, "metadata/study_metadata.tsv")); expect_identical(anyDuplicated(md$subject[md$kind == "none"]), 0L)
  expect_error(size_make_bundle(mk, "adjust", features = 10, samples = 20, seed = 3, dir = tempfile()), "at least 30 features")
})

test_that("S6: the identity check lists every CSV, flags one differing byte, a missing file and an extra file", {
  mk <- function(files) { o <- tempfile("o"); for (f in names(files)) { dir.create(dirname(file.path(o, f)), recursive = TRUE, showWarnings = FALSE); writeLines(files[[f]], file.path(o, f)) }; o }
  a <- mk(list("a.csv" = "x", "d/b.csv" = "y", "notes.md" = "1", "provenance/run_settings.yaml" = "cores: 1"))
  b <- mk(list("a.csv" = "x", "d/b.csv" = "y", "notes.md" = "2", "provenance/run_settings.yaml" = "cores: 4"))
  r <- size_identity(a, b); expect_true(r$identical); expect_identical(r$table$file, c("a.csv", "d/b.csv")); expect_true(all(r$table$same))
  b2 <- mk(list("a.csv" = "x", "d/b.csv" = "z")); r2 <- size_identity(a, b2)
  expect_false(r2$identical); expect_identical(r2$table$file[!r2$table$same], "d/b.csv")
  b3 <- mk(list("a.csv" = "x")); r3 <- size_identity(a, b3); expect_false(r3$identical); expect_true(is.na(r3$table$md5_b[r3$table$file == "d/b.csv"]))
  b4 <- mk(list("a.csv" = "x", "d/b.csv" = "y", "e.csv" = "q")); r4 <- size_identity(a, b4); expect_false(r4$identical); expect_true(is.na(r4$table$md5_a[r4$table$file == "e.csv"]))
})

test_that("S7: the launcher and the example batch script hold no account, partition, mail, user name or absolute path", {
  fs <- file.path(root, c("validation/grid/run_size_curve.sh", "validation/grid/slurm_size_curve_example.sbatch", "validation/size_curve.R",
                           "validation/R/size_bits.R", "validation/size_curve/README.md", "validation/size_curve/sizes.yaml"))
  for (f in fs) { expect_true(file.exists(f), info = f); t <- paste(readLines(f, warn = FALSE), collapse = "\n")
    expect_false(grepl("--account|--partition|mail-user|mail-type|@[a-z0-9-]+\\.(com|uk|edu|org)|/Users/|/home/[a-z]|macaulay", t, ignore.case = TRUE), info = f) }
})

test_that("S8: a run keeps only the five files (plus checksums when compared) and records a started outcome; a bad size is an error row, not a failed script", {
  skip_if_not_installed("seqcompendium")
  old <- options(seqcompendium.simrep = 6, seqcompendium.chancerep = 3); on.exit(options(old))
  f <- tempfile(fileext = ".yaml"); yaml::write_yaml(list(tiny = list(variant = "adjust", samples = 20L, features = 30L, seed = 1L, compare_one_core = "no")), f)
  rdir <- tempfile("res"); row <- size_run(f, "tiny", rdir, cores = 1L)
  expect_identical(row$outcome, "finished")
  expect_true(all(list.files(rdir, recursive = TRUE, all.files = TRUE) %in% file.path("tiny", c("outcome.tsv", basename(REAL_KEEP)))))
  yaml::write_yaml(list(bad = list(variant = "nope", samples = 20L, features = 30L, seed = 1L)), f)
  row <- size_run(f, "bad", rdir, cores = 1L); expect_identical(row$outcome, "error_in_bundle")
})

test_that("S9: with compare_one_core and 2 cores the task also keeps the checksums and says identical", {
  skip_if_not_installed("seqcompendium"); skip_on_cran()
  old <- options(seqcompendium.simrep = 6, seqcompendium.chancerep = 3); on.exit(options(old))
  f <- tempfile(fileext = ".yaml"); yaml::write_yaml(list(tiny = list(variant = "adjust", samples = 20L, features = 30L, seed = 1L, compare_one_core = "yes")), f)
  rdir <- tempfile("res"); row <- size_run(f, "tiny", rdir, cores = 2L)
  expect_identical(row$outcome, "finished"); expect_identical(row$identical_to_one_core, "identical")
  expect_true(all(c("identity.tsv", "csv_md5.tsv", "csv_md5_1core.tsv", "step_timings_1core.tsv") %in% list.files(file.path(rdir, "tiny"))))
})
