# The ten invented bundles of mark V-E10c (validation/PREREGISTRATION.md section 15.3), made by make_toy_bundle().
# ve10c_bundle(tag, dir, off): `off` is added to every generator seed and set.seed value; 0 for the mark, 500000 for the
# fresh-data confirmation after a fail (section 10.3).
VE10C_BUNDLES <- c("main", "long_planted", "long4tp", "long_div", "adjust", "planted_da", "spread", "adjust_370", "main_x4", "planted_da_nodenom")

ve10c_bundle <- function(tag, dir, off = 0L) {
  rd <- function(f) utils::read.delim(f, check.names = FALSE, stringsAsFactors = FALSE, na.strings = character(0), colClasses = "character")
  wr <- function(x, f) utils::write.table(x, f, sep = "\t", quote = FALSE, row.names = FALSE, na = "")
  stopifnot(tag %in% VE10C_BUNDLES); unlink(dir, recursive = TRUE)
  variant <- switch(tag, adjust_370 = "adjust", main_x4 = "main", planted_da_nodenom = "planted_da", tag)
  seed <- as.integer(if (tag %in% c("adjust_370", "main_x4")) 20261217 + off else 20261029 + off)
  suppressMessages(seqcompendium::make_toy_bundle(dir, variant, seed = seed))
  cf <- file.path(dir, "layers/toy_counts.tsv"); ff <- file.path(dir, "layers/toy_counts_features.tsv")
  df <- file.path(dir, "layers/toy_counts_denominators.tsv"); mf <- file.path(dir, "metadata/study_metadata.tsv")
  if (tag == "adjust_370") {
    cn <- rd(cf); fx <- rd(ff); n <- 370L; set.seed(1L + off); smp <- unique(cn$sample); nf <- sprintf("extraF%03d", seq_len(n))
    ex <- data.frame(sample = rep(smp, each = n), feature = rep(nf, length(smp)), value = as.character(stats::rnbinom(length(smp) * n, mu = 2, size = 1)), stringsAsFactors = FALSE)
    wr(rbind(cn, ex), cf); add <- fx[rep(1, n), ]; add$feature <- nf; add$label <- nf; wr(rbind(fx, add), ff)
  }
  if (tag == "main_x4") {
    copies <- function(x, cols, f = NULL) do.call(rbind, lapply(1:4, function(i) { y <- x
      if (i > 1) { for (cl in cols) y[[cl]] <- ifelse(nzchar(y[[cl]]), paste0(y[[cl]], "_r", i), y[[cl]]); if (!is.null(f)) y <- f(y) }; y }))
    cn <- rd(cf); md <- rd(mf); set.seed(2L + off)
    wr(copies(cn, "sample", function(y) { y$value <- as.character(stats::rpois(nrow(y), as.numeric(y$value))); y }), cf)
    wr(copies(md, c("sample", "subject")), mf); if (file.exists(df)) wr(copies(rd(df), "sample"), df)
  }
  if (tag == "planted_da_nodenom") {
    m <- yaml::read_yaml(file.path(dir, "manifest.yaml")); had <- 0L
    for (i in seq_along(m$layers)) if (!is.null(m$layers[[i]]$denominators)) { unlink(file.path(dir, m$layers[[i]]$denominators$file)); m$layers[[i]]$denominators <- NULL; had <- had + 1L }
    stopifnot(had == 1L); yaml::write_yaml(m, file.path(dir, "manifest.yaml"))
  }
  invisible(dir)
}
