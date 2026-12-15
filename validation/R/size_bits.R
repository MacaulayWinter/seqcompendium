# The invented size curve (job 6): how the engine's time and memory grow with samples and features, and whether it
# stays up. Invented tables only, grown from the engine's small toy bundle; never a validation mark, never counts
# towards a version tag. Reads nothing real, keeps no result (validation/size_curve/README.md).
# Uses real_cpu(), real_peak_gb() and REAL_KEEP from real_bits.R.

SIZE_LONGITUDINAL <- c("main", "no_controls", "long_planted", "long_div", "few_subjects", "long40", "long4tp", "long_zeroinfl")  # the toy's paired variants (R/toy.R)
SIZE_KEEP_1CORE <- c("provenance/step_timings.tsv", "provenance/run_settings.yaml")

size_table <- function(f) yaml::read_yaml(f)
size_design <- function(variant) if (variant %in% SIZE_LONGITUDINAL) "longitudinal" else "snapshot"
size_entry <- function(f, id) { x <- size_table(f)[[id]]; if (is.null(x)) stop("the sizes table has no size called ", id); c(list(id = id), x) }
size_id <- function(f, n) { ids <- names(size_table(f)); if (n < 1 || n > length(ids)) stop("the sizes table has no size number ", n, " (it has ", length(ids), ")"); ids[n] }

# Grows the toy bundle `variant` (made by `mk` = make_toy_bundle) to about `samples` study samples and `features`
# features, in folder `dir`. Study samples are copied whole (new sample and subject names, counts redrawn as Poisson
# around the copied counts); blanks and mocks stay as they are, once. Extra features are invented noise (negative
# binomial, own mean each, no group effect), so only the toy's own 30 features carry a planted effect. Returns the
# study samples and features actually made.
size_make_bundle <- function(mk, variant, features, samples, seed, dir) {
  if (features < 30) stop("a size needs at least 30 features (the toy's own)")
  suppressMessages(mk(dir, variant, seed = as.integer(seed)))
  rd <- function(f) utils::read.delim(file.path(dir, f), check.names = FALSE, stringsAsFactors = FALSE, na.strings = character(0), colClasses = "character")
  wr <- function(x, f) utils::write.table(x, file.path(dir, f), sep = "\t", quote = FALSE, row.names = FALSE, na = "")
  md <- rd("metadata/study_metadata.tsv"); cn <- rd("layers/toy_counts.tsv"); fx <- rd("layers/toy_counts_features.tsv"); dn <- rd("layers/toy_counts_denominators.tsv")
  study <- if ("kind" %in% names(md)) md$kind %in% c("none", "") else rep(TRUE, nrow(md))
  k <- max(1L, as.integer(round(samples / sum(study))))
  set.seed(seed)
  base <- matrix(as.numeric(cn$value), nrow = nrow(md), byrow = TRUE, dimnames = list(unique(cn$sample), fx$feature))[md$sample, , drop = FALSE]
  ren <- function(x, i) if (i > 1) ifelse(nzchar(x), paste0(x, "_r", i), x) else x
  m_study <- md[study, , drop = FALSE]; m_ctl <- md[!study, , drop = FALSE]
  parts <- lapply(seq_len(k), function(i) { y <- m_study; for (cl in intersect(c("sample", "subject"), names(y))) y[[cl]] <- ren(y[[cl]], i); y })
  cnt <- do.call(rbind, lapply(seq_len(k), function(i) { z <- base[study, , drop = FALSE]
    if (i > 1) z[] <- stats::rpois(length(z), z); rownames(z) <- parts[[i]]$sample; z }))
  md2 <- rbind(do.call(rbind, parts), m_ctl); cnt <- rbind(cnt, base[!study, , drop = FALSE])
  nx <- features - ncol(cnt)
  if (nx > 0) {
    nf <- sprintf("extraF%04d", seq_len(nx)); mu <- exp(stats::rnorm(nx, 0.5, 1.5)); ctl <- rep(c(FALSE, TRUE), c(sum(study) * k, sum(!study)))
    ex <- vapply(seq_len(nx), function(j) stats::rnbinom(nrow(cnt), mu = mu[j] * ifelse(ctl, 0.02, 1), size = 1), numeric(nrow(cnt)))
    cnt <- cbind(cnt, ex); colnames(cnt)[ncol(cnt) - nx + seq_len(nx)] <- nf
    add <- fx[rep(1, nx), ]; add$feature <- nf; add$label <- nf; if ("toy_class" %in% names(add)) add$toy_class <- "A"; fx <- rbind(fx, add)
  }
  wr(md2, "metadata/study_metadata.tsv"); wr(fx, "layers/toy_counts_features.tsv")
  wr(data.frame(sample = rep(md2$sample, each = ncol(cnt)), feature = rep(colnames(cnt), nrow(md2)), value = as.character(as.vector(t(cnt)))), "layers/toy_counts.tsv")
  d <- do.call(rbind, c(lapply(seq_len(k), function(i) { y <- dn[dn$sample %in% m_study$sample, , drop = FALSE]; y$sample <- ren(y$sample, i); y }), list(dn[dn$sample %in% m_ctl$sample, , drop = FALSE])))
  wr(d[match(md2$sample, d$sample), , drop = FALSE], "layers/toy_counts_denominators.tsv")
  list(samples = sum(study) * k, features = ncol(cnt))
}

# md5 of every CSV in two engine output folders, side by side. A single differing byte, a missing file or an extra
# file makes `identical` FALSE (V-E10b's rule: no tolerance).
size_identity <- function(a, b) {
  csv <- function(d) sort(list.files(d, pattern = "\\.csv$", recursive = TRUE), method = "radix")
  fs <- sort(union(csv(a), csv(b)), method = "radix")
  md5 <- function(d, f) vapply(f, function(x) if (file.exists(file.path(d, x))) unname(tools::md5sum(file.path(d, x))) else NA_character_, "")
  t <- data.frame(file = fs, md5_a = md5(a, fs), md5_b = md5(b, fs), stringsAsFactors = FALSE, row.names = NULL)
  t$same <- !is.na(t$md5_a) & !is.na(t$md5_b) & t$md5_a == t$md5_b
  list(identical = length(fs) > 0 && all(t$same), table = t)
}

# One size, start to end. Writes <rdir>/<id>/outcome.tsv before the engine starts ("started", so a killed task shows as
# such) and again at the end; keeps REAL_KEEP (and, when a 1-core run was asked for, its times and settings,
# csv_md5.tsv, csv_md5_1core.tsv and identity.tsv) and deletes everything else.
size_run <- function(table, id, rdir, cores = 1L) {
  s <- size_entry(table, id); cores <- as.integer(cores)
  keep_dir <- file.path(rdir, id); unlink(keep_dir, recursive = TRUE); dir.create(keep_dir, recursive = TRUE)
  work <- tempfile("size"); dir.create(work); on.exit(unlink(work, recursive = TRUE))
  compare <- identical(tolower(as.character(s$compare_one_core)), "yes") && cores > 1L
  row <- data.frame(size = id, design = size_design(s$variant), variant = s$variant, samples_asked = s$samples, features_asked = s$features,
                    samples = NA_integer_, features = NA_integer_, cores = cores, outcome = "started", message = "", seconds = NA_real_,
                    seconds_1core = NA_real_, identical_to_one_core = if (compare) "not yet" else "not asked", peak_gb_main_process = NA_real_,
                    engine_version = as.character(utils::packageVersion("seqcompendium")), cpu = real_cpu(), started = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
                    stringsAsFactors = FALSE)
  put <- function() utils::write.table(row, file.path(keep_dir, "outcome.tsv"), sep = "\t", quote = FALSE, row.names = FALSE)
  put()
  keep_opts <- c("seqcompendium.simrep", "seqcompendium.chancerep"); old <- options()[keep_opts]; on.exit(options(old), add = TRUE)
  if (!is.null(s$simrep)) options(seqcompendium.simrep = as.integer(s$simrep))        # absent = the engine's own production values
  if (!is.null(s$chancerep)) options(seqcompendium.chancerep = as.integer(s$chancerep))
  clean <- function(e) gsub("[[:space:]]+", " ", gsub(work, "<work>", conditionMessage(e), fixed = TRUE))
  stage <- "bundle"; bundle <- file.path(work, "bundle")
  run1 <- function(out, n) { t <- proc.time()[["elapsed"]]
    e <- tryCatch({ suppressMessages(suppressWarnings(seqcompendium::run_compendium(bundle, out, cores = n))); NULL }, error = function(e) e)
    list(err = e, secs = round(proc.time()[["elapsed"]] - t)) }
  err <- tryCatch({
    d <- size_make_bundle(seqcompendium::make_toy_bundle, s$variant, s$features, s$samples, s$seed, bundle)
    row$samples <- d$samples; row$features <- d$features; put(); stage <- "engine"; NULL }, error = function(e) e)
  out <- file.path(work, "out")
  if (is.null(err)) { r <- run1(out, cores); err <- r$err; row$seconds <- r$secs }
  row$outcome <- if (is.null(err)) "finished" else if (inherits(err, "seqcompendium_stop")) "stopped_by_design" else paste0("error_in_", stage)
  if (!is.null(err)) row$message <- clean(err)
  row$peak_gb_main_process <- real_peak_gb(); put()
  have <- REAL_KEEP[file.exists(file.path(out, REAL_KEEP))]; file.copy(file.path(out, have), file.path(keep_dir, basename(have)))
  if (compare && row$outcome == "finished") {
    gc(); out1 <- file.path(work, "out1"); r1 <- run1(out1, 1L); row$seconds_1core <- r1$secs
    if (is.null(r1$err)) {
      id_ <- size_identity(out1, out)
      row$identical_to_one_core <- if (id_$identical) "identical" else paste0("DIFFERENT (", sum(!id_$table$same), " of ", nrow(id_$table), " files)")
      w <- function(x, f) utils::write.table(x, file.path(keep_dir, f), sep = "\t", quote = FALSE, row.names = FALSE)
      w(id_$table, "identity.tsv"); w(id_$table[, c("file", "md5_b")], "csv_md5.tsv"); w(id_$table[, c("file", "md5_a")], "csv_md5_1core.tsv")
      h <- SIZE_KEEP_1CORE[file.exists(file.path(out1, SIZE_KEEP_1CORE))]
      file.copy(file.path(out1, h), file.path(keep_dir, sub("(\\.[a-z]+)$", "_1core\\1", basename(h))))
    } else row$identical_to_one_core <- paste0("not compared: the 1-core run did not finish (", clean(r1$err), ")")
    put()
  }
  row
}
