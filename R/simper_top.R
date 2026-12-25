# The feature names SIMPER ranks first (largest average Bray-Curtis contribution over between-group sample pairs).
# vegan::simper() builds every pair at once, so its memory grows with the number of sample pairs
# (about 9 GB at 800 samples in two equal groups, 1069 features; it was the step that stopped a run at 936 samples).
# This walks the pairs one sample at a time and returns the same ranking, with memory that grows with samples x features.
simper_top <- function(m, g, k = 3) {
  m <- as.matrix(m); g <- droplevels(as.factor(g)); lv <- levels(g)
  if (length(lv) != 2L) stop("simper_top compares two groups")
  a <- m[g == lv[1], , drop = FALSE]; b <- m[g == lv[2], , drop = FALSE]
  ra <- rowSums(a); rb <- rowSums(b); tot <- numeric(ncol(m))
  for (i in seq_len(nrow(a))) {
    d <- abs(sweep(b, 2, a[i, ], "-")) / (ra[i] + rb)      # one row per sample of the second group
    d[!is.finite(d)] <- 0                                  # a pair of empty samples contributes nothing
    tot <- tot + colSums(d)
  }
  avg <- tot / (nrow(a) * nrow(b)); names(avg) <- colnames(m)
  names(avg)[order(avg, decreasing = TRUE)][seq_len(min(k, length(avg)))]
}
