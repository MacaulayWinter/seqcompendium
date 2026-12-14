# Real-size robustness runner. Invented tables only. Run from the repository root:
#   Rscript -e 'testthat::test_dir("validation/tests")'
here <- if (dir.exists("validation/R")) "validation/R" else "../R"
source(file.path(here, "real_bits.R"))
root <- normalizePath(file.path(here, "..", ".."))

# An invented study in the archive's layout. style: "biom" (comment line), "plain" (header first), "rownames" (the
# metadata header lacks the id column).
invented <- function(sdir, study, style = "biom", n = 12, nf = 40) {
  d <- file.path(sdir, study); dir.create(d, recursive = TRUE); set.seed(5)
  s <- sprintf("s%02d", seq_len(n)); g <- rep(c("H", "X"), each = n / 2)
  m <- matrix(stats::rnbinom(n * nf, mu = 30, size = 2), nf, n); m[nf, ] <- c(5, rep(0, n - 1))   # one feature below 10%
  tab <- function(f, cols) { con <- file(f, "w"); if (style == "biom") writeLines("# Constructed from biom file", con)
    writeLines(paste(c("#OTU ID", s[cols]), collapse = "\t"), con); for (i in seq_len(nf)) writeLines(paste(c(sprintf("f%02d", i), m[i, cols]), collapse = "\t"), con); close(con) }
  tab(file.path(d, paste0(study, "_ASVs_table.tsv")), seq_len(n)); tab(file.path(d, paste0(study, "_ASVs_table_rare.tsv")), seq_len(n - 1))
  meta <- paste(s, g, sep = "\t")
  writeLines(c(if (style == "rownames") "city" else "sampleid\tcomparison", meta), file.path(d, paste0(study, "_metadata.tsv")))
  list(study = study, meta_file = paste0(study, "_metadata.tsv"), id_column = if (style == "rownames") "" else "sampleid",
             group_column = if (style == "rownames") "city" else "comparison", reference = "H", level = "X", sample_set = "rarefied", readable = "yes", note = "")
}

put_table <- function(s, f) yaml::write_yaml(stats::setNames(list(s[setdiff(names(s), "study")]), s$study), f)

test_that("both table layouts and an unnamed id column give the same bundle: rarefied samples, 10% filter", {
  for (style in c("biom", "plain", "rownames")) {
    sdir <- tempfile("studies"); s <- invented(sdir, "toyA", style); b <- tempfile("bundle")
    expect_identical(real_write_bundle(sdir, s, b), c(39L, 11L))
    md <- utils::read.delim(file.path(b, "metadata/study_metadata.tsv"))
    expect_identical(md$sample, sprintf("s%02d", 1:11)); expect_identical(sum(md$group == "H"), 6L)
  }
})

test_that("a run keeps only outcome, errors, times and settings, and no result file", {
  skip_if_not_installed("seqcompendium")
  old <- options(seqcompendium.simrep = 6, seqcompendium.chancerep = 3); on.exit(options(old))
  sdir <- tempfile("studies"); s <- invented(sdir, "toyA"); tab <- tempfile(fileext = ".yaml"); rdir <- tempfile("res")
  put_table(s, tab)
  row <- real_run(sdir, tab, rdir, "toyA")
  expect_identical(row$outcome, "finished")
  expect_true(all(list.files(rdir, recursive = TRUE, all.files = TRUE) %in% file.path("toyA", c("outcome.tsv", basename(REAL_KEEP)))))
  expect_true(file.exists(file.path(rdir, "toyA", "step_timings.tsv")))
})

test_that("an unreadable table is recorded as an error in the bundle stage, not a failed script", {
  skip_if_not_installed("seqcompendium")
  sdir <- tempfile("studies"); s <- invented(sdir, "toyA"); s$group_column <- "nope"; tab <- tempfile(fileext = ".yaml"); rdir <- tempfile("res")
  put_table(s, tab)
  row <- real_run(sdir, tab, rdir, "toyA")
  expect_identical(row$outcome, "error_in_bundle"); expect_match(row$message, "no column nope", fixed = TRUE)
})

test_that("extraction takes only the listed studies' files and never a link", {
  w <- tempfile("arc"); sdir <- file.path(w, "Hackathon", "Studies"); invented(sdir, "toyA"); invented(sdir, "toyB")
  unlink(file.path(sdir, "toyA", "toyA_ASVs_table_rare.tsv")); file.symlink("/etc/hosts", file.path(sdir, "toyA", "toyA_ASVs_table_rare.tsv"))
  tarball <- tempfile(fileext = ".tar.gz"); stopifnot(system2("tar", c("-czf", tarball, "-C", w, "Hackathon")) == 0)
  list <- tempfile(); writeLines("toyA", list); val <- tempfile("val")
  sha <- digest::digest(file = tarball, algo = "sha256")
  owd <- setwd(root); on.exit(setwd(owd))
  status <- system2("bash", c("validation/grid/prepare_real_sizes.sh", list), stdout = FALSE, stderr = FALSE,
                    env = c(paste0("VAL=", val), paste0("TARBALL=", tarball), paste0("NEARING_SHA256=", sha)))
  expect_identical(status, 0L)
  got <- sort(list.files(file.path(val, "nearing"), recursive = TRUE, all.files = TRUE))
  expect_identical(got, file.path("Hackathon/Studies/toyA", c("toyA_ASVs_table.tsv", "toyA_metadata.tsv")))
})

test_that("the committed study table is complete and each study name is safe for the launcher", {
  x <- yaml::read_yaml(file.path(root, "validation/real_sizes/studies.yaml"))
  expect_identical(length(x), 39L); expect_identical(anyDuplicated(names(x)), 0L)
  expect_true(all(grepl("^[A-Za-z0-9_]+$", names(x))))
  for (s in x) { expect_true(all(vapply(s, is.character, TRUE))); expect_true(s$reference != s$level && nzchar(s$reference) && nzchar(s$level)) }
})
