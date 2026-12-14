# Running the engine on real public tables for robustness, speed and memory only. Nothing here reads, counts or keeps
# a result: only whether the run finished, the errors, the step times and the memory (validation/real_sizes/README.md).

REAL_KEEP <- c("provenance/errors.csv", "provenance/step_timings.tsv", "provenance/run_settings.yaml", "provenance/engine.yaml")

real_lines <- function(f) sub("\r$", "", readLines(f, warn = FALSE))

# The first column of a feature table's header line and how many lines come before it. Some tables start with a
# "# Constructed from biom file" line, others with the header itself.
real_skip <- function(f) if (startsWith(readLines(f, n = 1, warn = FALSE), "# Constructed")) 1L else 0L

real_header <- function(f) strsplit(sub("\r$", "", readLines(f, n = real_skip(f) + 1L, warn = FALSE)[real_skip(f) + 1L]), "\t", fixed = TRUE)[[1]][-1]

# Samples -> group, without the empty and NA ones. Where the header names one column fewer than the rows have, the
# unnamed first column holds the sample ids.
real_meta <- function(f, id_column, group_column) {
  x <- strsplit(real_lines(f), "\t", fixed = TRUE); x <- x[lengths(x) > 0]
  h <- x[[1]]; body <- x[-1]
  if (length(body) && length(body[[1]]) == length(h) + 1L) h <- c("", h)
  i <- if (nzchar(id_column)) match(id_column, h) else 1L; g <- match(group_column, h)
  if (is.na(i) || is.na(g)) stop("the metadata file has no column ", if (is.na(g)) group_column else id_column)
  v <- trimws(vapply(body, function(r) if (length(r) >= g) r[g] else "", ""))
  keep <- !v %in% c("", "NA")
  stats::setNames(v[keep], vapply(body[keep], function(r) r[i], ""))
}

# Features x samples for the named samples, keeping features present in at least 10% of them.
real_table <- function(f, samples) {
  dt <- data.table::fread(f, skip = real_skip(f), header = TRUE, sep = "\t", showProgress = FALSE)
  keep <- intersect(samples, names(dt)[-1])
  nz <- integer(nrow(dt)); for (k in keep) nz <- nz + (dt[[k]] > 0)
  rows <- nz >= 0.10 * length(keep)
  if (!any(rows)) stop("no feature is present in 10% of the samples")
  m <- vapply(keep, function(k) as.numeric(dt[[k]][rows]), numeric(sum(rows)))
  matrix(m, nrow = sum(rows), dimnames = list(as.character(dt[[1]][rows]), keep))
}

# Writes the study described by `s` (one row of studies.yaml) as an engine bundle in folder b.
real_write_bundle <- function(sdir, s, b) {
  d <- file.path(sdir, s$study)
  g <- real_meta(file.path(d, s$meta_file), s$id_column, s$group_column)
  tab <- file.path(d, paste0(s$study, "_ASVs_table.tsv"))
  samples <- names(g)
  if (s$sample_set == "rarefied") samples <- intersect(samples, real_header(file.path(d, paste0(s$study, "_ASVs_table_rare.tsv"))))
  m <- real_table(tab, samples)
  dir.create(file.path(b, "metadata"), recursive = TRUE); dir.create(file.path(b, "layers"))
  put <- function(x, f) utils::write.table(x, file.path(b, f), sep = "\t", quote = FALSE, row.names = FALSE)
  put(data.frame(sample = colnames(m), group = unname(g[colnames(m)])), "metadata/study_metadata.tsv")
  utils::write.csv(data.frame(column = "group", role = "predictor", type = "categorical", levels = paste(s$reference, s$level, sep = "|"), description = s$group_column),
                   file.path(b, "metadata/column_guide.csv"), row.names = FALSE)
  put(data.frame(sample = rep(colnames(m), each = nrow(m)), feature = rep(rownames(m), ncol(m)), value = as.vector(m)), "layers/asv.tsv")
  put(data.frame(feature = rownames(m), label = rownames(m)), "layers/asv_features.tsv")
  yaml::write_yaml(list(bundle_version = 1L, produced_by = list(pipeline = "real-size robustness run", dataset = s$study),
                        metadata = list(table = "metadata/study_metadata.tsv", column_guide = "metadata/column_guide.csv"),
                        layers = list(list(name = "asv", file = "layers/asv.tsv", unit = "count", feature_level = "ASV", features = "layers/asv_features.tsv",
                                           feature_columns = list(label = "label"), source = list(tool = "public study table", version = "as downloaded")))),
                   file.path(b, "manifest.yaml"))
  dim(m)
}

real_study <- function(table, study) {
  s <- yaml::read_yaml(table)[[study]]
  if (is.null(s)) stop("the study table has no entry for ", study)
  s <- c(list(study = study), s)
  if (s$readable != "yes") stop("the study table marks ", study, " as not readable: ", s$note)
  s
}

# Peak resident memory of this process in GB (Linux only; forked workers are not counted), else NA.
real_peak_gb <- function() {
  if (!file.exists("/proc/self/status")) return(NA_real_)
  h <- grep("^VmHWM:", readLines("/proc/self/status"), value = TRUE)
  if (length(h)) round(as.numeric(gsub("[^0-9]", "", h)) / 1024^2, 2) else NA_real_
}

real_cpu <- function() {
  if (file.exists("/proc/cpuinfo")) { x <- grep("^model name", readLines("/proc/cpuinfo"), value = TRUE); if (length(x)) return(sub("^[^:]*: *", "", x[1])) }
  R.version$arch
}

# One study, start to end. Writes <rdir>/<study>/outcome.tsv before the engine starts (outcome "started", so a killed
# task shows as such) and again at the end, copies REAL_KEEP beside it and deletes everything else the engine wrote.
real_run <- function(sdir, table, rdir, study, cores = 1L) {
  s <- real_study(table, study)
  keep_dir <- file.path(rdir, study); unlink(keep_dir, recursive = TRUE); dir.create(keep_dir, recursive = TRUE)
  work <- tempfile("real"); dir.create(work); on.exit(unlink(work, recursive = TRUE))
  row <- data.frame(study = study, outcome = "started", message = "", samples = NA_integer_, features = NA_integer_, cores = cores,
                    seconds = NA_real_, peak_gb_main_process = NA_real_, engine_version = as.character(utils::packageVersion("seqcompendium")),
                    cpu = real_cpu(), started = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))
  put <- function() utils::write.table(row, file.path(keep_dir, "outcome.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
  put()
  t0 <- proc.time()[["elapsed"]]; out <- file.path(work, "out"); stage <- "bundle"
  err <- tryCatch({
    d <- real_write_bundle(sdir, s, file.path(work, "bundle")); row$features <- d[1]; row$samples <- d[2]; put()
    stage <- "engine"
    suppressMessages(suppressWarnings(seqcompendium::run_compendium(file.path(work, "bundle"), out, cores = cores)))
    NULL
  }, error = function(e) e)
  row$outcome <- if (is.null(err)) "finished" else if (inherits(err, "seqcompendium_stop")) "stopped_by_design" else paste0("error_in_", stage)
  if (!is.null(err)) row$message <- gsub("[[:space:]]+", " ", gsub(work, "<work>", conditionMessage(err), fixed = TRUE))
  row$seconds <- round(proc.time()[["elapsed"]] - t0); row$peak_gb_main_process <- real_peak_gb()
  put()
  have <- REAL_KEEP[file.exists(file.path(out, REAL_KEEP))]
  file.copy(file.path(out, have), file.path(keep_dir, basename(have)))
  row
}
