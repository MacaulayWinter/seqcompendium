# Keeping each grid run's evidence (approved 2026-11-29): the run's key outputs and the generator's truth, as one
# archive per run, so that a mark can be scored again, or checked, after the work folder has gone.
# Base R and yaml only.

KEEP_FILES <- c("05_leads/leads.csv", "02_method_choice/override.csv", "02_method_choice/simulation/calibration.csv",
                "02_method_choice/simulation/per_dataset.csv", "01_profile/prevalence_screen_decision.csv",
                "01_profile/prevalence_screen_removed.csv", "03_results/Q0_contaminants/results.csv")
KEEP_DIRS <- c("04_agreement", "provenance")

# o: the engine's output folder (it may be missing or half written, if the engine stopped); truth: the generator's truth.
# Writes <keep_dir>/<name>.tar.gz and returns its path. Files the run did not write are skipped. Stops if the
# archive cannot be written completely: a run without its archive must not look finished.
keep_run <- function(o, truth, keep_dir, name) {
  fail <- function(why) stop(sprintf("the run's evidence could not be kept (%s): %s", name, why), call. = FALSE)
  dir.create(keep_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(keep_dir)) fail(sprintf("%s is not a folder", keep_dir))
  keep_dir <- normalizePath(keep_dir)
  have <- c(KEEP_FILES, unlist(lapply(KEEP_DIRS, function(d) file.path(d, list.files(file.path(o, d), recursive = TRUE, all.files = TRUE)))))
  have <- have[file.exists(file.path(o, have))]
  stage <- tempfile("keep_stage"); on.exit(unlink(stage, recursive = TRUE), add = TRUE)
  for (f in have) {
    to <- file.path(stage, name, f); dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
    if (!file.copy(file.path(o, f), to)) fail(sprintf("%s could not be copied", f))
  }
  dir.create(file.path(stage, name), recursive = TRUE, showWarnings = FALSE)
  yaml::write_yaml(truth, file.path(stage, name, "truth.yaml"))
  dest <- file.path(keep_dir, paste0(name, ".tar.gz")); part <- paste0(dest, ".part")
  unlink(c(dest, part))
  old <- setwd(stage); on.exit(setwd(old), add = TRUE, after = FALSE)
  utils::tar(part, files = name, compression = "gzip", tar = "internal")
  # Read the archive back before it gets its final name.
  got <- utils::untar(part, list = TRUE, tar = "internal")
  missing <- setdiff(file.path(name, c(have, "truth.yaml")), got)
  if (length(missing)) { unlink(part); fail(sprintf("the archive lacks %s", paste(missing, collapse = ", "))) }
  if (!file.rename(part, dest)) fail("the archive could not be renamed")
  invisible(dest)
}
