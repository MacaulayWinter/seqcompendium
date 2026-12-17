# units.R: the comparisons every per-contrast question makes.
#
# A unit is one layer x grouping predictor x timepoint x block x level, with
# that level and the reference level only. Time and blocks are never pooled
# (X0124). A unit that cannot be tested says why.

# Why a predictor gives no comparison in a cell at all, or NULL when some level can be set against the reference.
no_comparison_reason <- function(p, ref, lv, values) {
  present <- intersect(lv, unique(values))
  if (length(setdiff(present, ref))) return(NULL)
  if (!length(present)) return(sprintf("`%s` has no value for any sample here, so there are no groups to compare", p))
  sprintf("`%s` has only one group here (%s), so there is nothing to compare it with", p, present)
}

contrast_units <- function(layers, des, cells) {
  st <- des$study; out <- list()
  for (nm in names(layers)) for (p in des$grouping) {
    lv <- des$levels_of(p)
    if (!length(lv)) {
      out[[length(out) + 1]] <- list(layer = nm, predictor = p, contrast = NA, timepoint = "all", block = "all",
                                     testable = FALSE, reason = sprintf("`%s` has no levels listed in the column guide, so no reference level is declared", p))
      next
    }
    ce <- merge(cells, st[, c("sample", p, if (!is.na(des$subject)) des$subject), drop = FALSE], by = "sample")
    ce <- ce[ce$sample %in% layers[[nm]]$data$sample, , drop = FALSE]   # only samples with data in this layer (D49)
    for (cell in unique(paste(ce$timepoint, ce$block, sep = "\r"))) {
      tb <- strsplit(cell, "\r", fixed = TRUE)[[1]]
      d <- ce[ce$timepoint == tb[1] & ce$block == tb[2] & !is.na(ce[[p]]), , drop = FALSE]
      ref <- lv[1]
      none <- no_comparison_reason(p, ref, lv, d[[p]])
      if (!is.null(none)) out[[length(out) + 1]] <- list(layer = nm, predictor = p, contrast = NA, timepoint = tb[1], block = tb[2], testable = FALSE, reason = none)
      for (lvl in setdiff(intersect(lv, unique(d[[p]])), ref)) {
        a <- sort(d$sample[d[[p]] == ref]); b <- sort(d$sample[d[[p]] == lvl])
        subj <- if (!is.na(des$subject)) d[[des$subject]][d$sample %in% c(a, b)] else character(0)
        reason <- if (any(duplicated(stats::na.omit(subj)))) "a subject has more than one sample in this timepoint and block; the paired model is built at milestone E5"
          else if (min(length(a), length(b)) < rule("R-MINGRP")) sprintf("a group has fewer than %d samples (rule R-MINGRP)", rule("R-MINGRP"))
          else NA_character_
        out[[length(out) + 1]] <- list(layer = nm, predictor = p, contrast = sprintf("%s vs %s", lvl, ref), timepoint = tb[1], block = tb[2],
                                       reference = ref, level = lvl, ref_samples = a, level_samples = b,
                                       testable = is.na(reason), reason = reason)
      }
    }
  }
  out
}

# The unit's counts (samples x features, reference samples first), its group
# factor (reference first) and its denominator (or library size if none).
unit_data <- function(u, layer, des = NULL) {
  s <- c(u$ref_samples, u$level_samples)
  m <- wide(layer, s)[s, , drop = FALSE]
  g <- factor(rep(c(u$reference, u$level), c(length(u$ref_samples), length(u$level_samples))), levels = c(u$reference, u$level))
  # Covariates for this comparison (CLAUDE.md D24); none when des is not given.
  adj <- if (is.null(des)) list(cov = NULL, adjusted_for = "not adjusted") else adjustment_for(s, des, u$predictor, stats::model.matrix(~ g))
  den <- NULL
  if (!is.null(layer$denominators)) {
    col <- names(layer$spec$denominators$columns)[1]
    den <- suppressWarnings(as.numeric(layer$denominators[[col]][match(s, layer$denominators$sample)]))   # text becomes NA, which den_unusable() catches
  }
  list(m = m, g = g, den = den, lib = rowSums(m), samples = s, cov = adj$cov, adjusted_for = adj$adjusted_for)
}

# Features kept for per-feature tests: present in at least R-PREV of the
# samples of at least one of the two groups.
prevalent <- function(m, g) {
  colnames(m)[vapply(seq_len(ncol(m)), function(k) any(tapply(m[, k] > 0, g, mean) >= rule("R-PREV")), TRUE)]
}

unit_key <- function(u) data.frame(layer = u$layer, predictor = u$predictor, contrast = u$contrast %||% NA_character_,
                                   timepoint = u$timepoint, block = u$block, stringsAsFactors = FALSE)

clr <- function(m) { l <- log(m + rule("R-PSEUDO")); l - rowMeans(l) }

seed_for <- function(offset) rule("R-SEED") + offset

# Packages a method loads on its first call, after the engine has set its seed.
# snow draws random numbers when it loads, so the first call in an R session
# would follow a different random stream from every later one (V-E10).
# DivNet's MCmat asks for doParallel, foreach and doSNOW even with ncores = 1
# (it uses `&`, which does not short-circuit). They are loaded before the seed.
load_before_seed <- function(pkgs) for (p in pkgs) suppressMessages(requireNamespace(p, quietly = TRUE))
DIVNET_LOADS <- c("doParallel", "foreach", "doSNOW", "snow")

# The per-sample offset: the denominator when the layer has one, else library
# size. (Not `%||%`, which keeps only the first element.)
offset_of <- function(ud) if (is.null(ud$den)) ud$lib else ud$den

# A denominator that cannot be an offset: missing (blank or text), infinite, zero or negative, for any sample.
# No input check rejects such a value, so every use of the denominators asks this first (E5, D77; found again by the
# 2026-12-05 mutation sweep, where an infinite one reached the models and stopped the run).
den_unusable <- function(den) anyNA(den) || any(!is.finite(den)) || any(den <= 0)

# The reason a comparison is not analysed when a denominator it needs is unusable, naming the samples and what to do (W93).
# It starts with LONG_DEN_REASON, the text the longitudinal path uses, so both say the same thing first.
den_reason <- function(den, samples) {
  bad <- samples[is.na(den) | !is.finite(den) | den <= 0]
  sprintf("%s: %s. Correct the value in the denominators file (or remove the denominators from the manifest) and run again; this comparison is not analysed until then",
          LONG_DEN_REASON, paste(bad, collapse = ", "))
}

# The composition distance (robust Aitchison) is defined by the log-ratios between features: with 2 features there is one
# log-ratio, and the method's rank estimate fails on some data sets (about 4 in 10 of random ones). Below 3 features
# with counts no distance is computed and the comparison says why.
MIN_COMPOSITION_FEATURES <- 3L
COMPOSITION_REASON <- sprintf("fewer than %d features have counts in this comparison, so the composition distance (robust Aitchison) cannot be computed", MIN_COMPOSITION_FEATURES)
# The method also fails on some sparse data with 3 or 4 features (a singular system; about 1 in 20 random sparse sets), so
# a failure is recorded in provenance/errors.csv and gives NULL, which the callers report as COMPOSITION_FAILED_REASON.
COMPOSITION_FAILED_REASON <- "the composition distance (robust Aitchison) could not be computed for these samples (the method failed on this data; the message is in provenance/errors.csv)"
composition_distance <- function(m) {
  if (ncol(m) < MIN_COMPOSITION_FEATURES) return(NULL)
  tryCatch(vegan::vegdist(m, method = "robust.aitchison"), error = caught("composition distance (robust Aitchison)", sprintf("%d samples, %d features", nrow(m), ncol(m))))
}
