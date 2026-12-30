# q2.R: Q2, does within-sample diversity differ? (design §5.2, S1 snapshot row)
#
# Default: Hill numbers q = 0, 1, 2 at equal sample coverage (iNEXT, catalogue
# A02), then a Welch test of each group against the reference level, within
# each timepoint and block (never pooled). Benjamini-Hochberg within each
# contrast x timepoint x block, over the three orders q.
# The agreement set (rarefied plug-in Hill numbers; DivNet was removed from it, see q2_agreement) is in
# questions.R. Not built yet (stated in every result): leave-one-out (E6),
# adjustment for batch or a second predictor, paired and longitudinal models (E5).

# The method_role of a result whose adjusted model failed the skewness check and was kept.
Q2_KEPT_ROLE <- "default, check failed (skewed residuals)"

hill_at_equal_coverage <- function(m) {
  keep <- rowSums(m) > 0
  x <- lapply(which(keep), function(i) as.numeric(m[i, ]))
  names(x) <- rownames(m)[keep]
  # nboot = 0: no bootstrap, so the estimates are deterministic (mark E1-M11).
  est <- iNEXT::estimateD(x, q = c(0, 1, 2), datatype = "abundance", base = "coverage", nboot = 0)
  data.frame(sample = est$Assemblage, q_order = est$Order.q, hill = est$qD, coverage = est$SC, m = est$m, method = est$Method,
             stringsAsFactors = FALSE)
}

# `hill` is the Hill-number calculation; it is an argument only so that tests can hand in chosen values.
q2_alpha <- function(layers, des, cells, hill = hill_at_equal_coverage) {
  # (D24) each comparison adjusted for batch and the other predictors where the safeguard allows.
  st <- des$study; per_sample <- list(); res <- list(); diag <- list(); skipped <- list()
  for (nm in names(layers)) {
    L <- layers[[nm]]
    if (L$spec$unit != "count") {
      skipped[[length(skipped) + 1]] <- data.frame(layer = nm, reason = sprintf("Q2 for unit %s is not built yet (milestone E8).", L$spec$unit))
      next
    }
    m <- wide(L, st$sample)
    empty <- rownames(m)[rowSums(m) == 0]
    h <- hill(m)
    h <- merge(h, cells, by = "sample")
    h <- merge(h, st[, c("sample", des$grouping), drop = FALSE], by = "sample")
    per_sample[[nm]] <- cbind(layer = nm, h)
    for (p in des$grouping) {
      lv <- des$levels_of(p)
      if (!length(lv)) {
        skipped[[length(skipped) + 1]] <- data.frame(layer = nm, reason = sprintf("`%s` has no levels listed in the column guide, so no reference level is declared; add levels (reference first) to compare its groups.", p))
        next
      }
      for (cell in unique(paste(h$timepoint, h$block, sep = "\r"))) {
        tp <- strsplit(cell, "\r", fixed = TRUE)[[1]]
        d <- h[h$timepoint == tp[1] & h$block == tp[2] & !is.na(h[[p]]), , drop = FALSE]
        ref <- lv[1]
        none <- no_comparison_reason(p, ref, lv, d[[p]])
        if (!is.null(none)) skipped[[length(skipped) + 1]] <- data.frame(layer = nm, predictor = p, contrast = NA_character_, timepoint = tp[1], block = tp[2], reason = sprintf("%s.", none))
        # A subject twice in one cell breaks the Welch test's independence.
        subj <- if (!is.na(des$subject)) st[[des$subject]][match(d$sample[d$q_order == 0], st$sample)] else character(0)
        paired_cell <- any(duplicated(stats::na.omit(subj)))
        for (lvl in setdiff(intersect(lv, unique(d[[p]])), ref)) {
          rows <- list()
          for (qq in c(0, 1, 2)) {
            a <- d$hill[d[[p]] == ref & d$q_order == qq]; b <- d$hill[d[[p]] == lvl & d$q_order == qq]
            r <- data.frame(layer = nm, predictor = p, contrast = sprintf("%s vs %s", lvl, ref), timepoint = tp[1], block = tp[2],
                            q_order = qq, n_reference = length(a), n_level = length(b),
                            mean_reference = if (length(a)) mean(a) else NA, mean_level = if (length(b)) mean(b) else NA,
                            effect = NA_real_, ci_low = NA_real_, ci_high = NA_real_, p = NA_real_, status = NA_character_, reason = NA_character_,
                            method_id = "A02", method_role = "default", caveat = "", adjusted_for = "not adjusted")
            fit <- NULL; adjusted <- FALSE
            if (paired_cell) {
              r$status <- "not_testable"; r$reason <- "a subject has more than one sample in this timepoint and block; the paired model is built at milestone E5"
            } else if (length(a) < rule("R-MINGRP") || length(b) < rule("R-MINGRP")) {
              r$status <- "not_testable"; r$reason <- sprintf("a group has fewer than %d samples (rule R-MINGRP)", rule("R-MINGRP"))
            } else if (length(unique(signif(c(a, b), 10))) < 2) {
              # The Hill number is the same in every sample of this comparison: nothing to test (user's choice B, 2026-12-18; before, effect 0 with p = 1
              # on the Welch path, or a p-value from rounding noise on the adjusted path).
              r$status <- "not_testable"; r$reason <- LONG_CONST_REASON
            } else {
              r$effect <- mean(b) - mean(a)
              # Adjusted for batch and the other predictors (D24) when any apply:
              # a linear model; otherwise Welch's test.
              sa <- d$sample[d[[p]] == ref & d$q_order == qq]; sb <- d$sample[d[[p]] == lvl & d$q_order == qq]
              gg <- factor(rep(c(ref, lvl), c(length(sa), length(sb))), levels = c(ref, lvl))
              adj <- adjustment_for(c(sa, sb), des, p, stats::model.matrix(~ gg))
              r$adjusted_for <- adj$adjusted_for
              adjusted <- !is.null(adj$cov)
              if (adjusted) {
                fit <- stats::lm(stats::as.formula(paste("h ~", cov_terms(adj$cov), "gg")), data.frame(h = c(a, b), adj$cov, gg = gg))
                co <- summary(fit)$coefficients; k <- paste0("gg", lvl); ci <- stats::confint(fit)[k, ]
                r$effect <- co[k, 1]; r$p <- co[k, 4]; r$ci_low <- ci[1]; r$ci_high <- ci[2]; r$method_id <- "A02lm"
              } else {
                tt <- tryCatch(stats::t.test(b, a, var.equal = FALSE), error = caught("Q2 Welch test", sprintf("%s, %s, timepoint %s, block %s, Hill q = %d", nm, r$contrast, tp[1], tp[2], qq)))
                if (is.null(tt)) {
                  # Both groups constant: no variation to test against.
                  if (r$effect == 0) { r$status <- "not_testable"; r$reason <- LONG_CONST_REASON } else { r$status <- "not_testable"; r$reason <- "no variation within either group" }
                } else { r$p <- tt$p.value; r$ci_low <- tt$conf.int[1]; r$ci_high <- tt$conf.int[2] }
              }
            }
            rows[[length(rows) + 1]] <- r
            # Residual checks (design section 6), on the fitted model's residuals (the group-mean residuals where
            # there are no covariates). Skewed, no covariates: the rank-based Wilcoxon test (K02), with a caveat.
            # Skewed, covariates in the model: the adjusted model is kept, the check is recorded as failed, and the
            # result cannot be tier 1 (a deviation from design section 6, approved 2026-11-29).
            res_all <- if (adjusted && !is.null(fit)) unname(stats::residuals(fit)) else c(a - mean(a), b - mean(b))
            sk <- if (length(res_all) > 2 && stats::sd(res_all) > 0) mean(res_all^3) / stats::sd(res_all)^3 else NA
            k <- length(rows)
            failed <- is.finite(sk) && abs(sk) > rule("R-SKEW")
            action <- if (!failed) "none needed" else if (adjusted) "kept the adjusted linear model, with a caveat" else "moved to the Wilcoxon rank-sum test"
            if (failed && is.finite(rows[[k]]$p)) {
              if (adjusted) {
                rows[[k]]$method_role <- Q2_KEPT_ROLE
                rows[[k]]$caveat <- sprintf("residual skewness %.2f exceeds R-SKEW (%s); the linear model and its adjustment were kept although this check failed, so read its p-value and interval with caution", sk, rule("R-SKEW"))
              } else {
                rows[[k]]$p <- suppressWarnings(stats::wilcox.test(b, a)$p.value)
                rows[[k]]$ci_low <- NA; rows[[k]]$ci_high <- NA
                rows[[k]]$method_id <- "K02"; rows[[k]]$method_role <- "fallback rung 1"
                rows[[k]]$adjusted_for <- paste0("not adjusted (rank test); ", rows[[k]]$adjusted_for)
                rows[[k]]$caveat <- sprintf("residual skewness %.2f exceeds R-SKEW (%s), so the Welch test was replaced by the Wilcoxon rank-sum test", sk, rule("R-SKEW"))
              }
            }
            diag[[length(diag) + 1]] <- data.frame(layer = nm, predictor = p, contrast = r$contrast, timepoint = tp[1], block = tp[2], q_order = qq,
                                                   residual_skewness = sk,
                                                   sd_ratio = if (length(a) > 1 && length(b) > 1 && min(stats::sd(a), stats::sd(b)) > 0) max(stats::sd(a), stats::sd(b)) / min(stats::sd(a), stats::sd(b)) else NA,
                                                   failed = failed, action = action)
          }
          rows <- do.call(rbind, rows)
          tested <- !is.na(rows$p)
          rows$q <- NA_real_
          rows$q[tested] <- stats::p.adjust(rows$p[tested], method = "BH")
          rows$status[tested] <- ifelse(rows$q[tested] <= rule("R-FDR"), "lead", "no_evidence")
          res[[length(res) + 1]] <- rows
        }
      }
    }
    if (length(empty)) skipped[[length(skipped) + 1]] <- data.frame(layer = nm, reason = sprintf("%d study sample(s) with no reads were left out of Q2: %s.", length(empty), paste(empty, collapse = ", ")))
  }
  list(per_sample = if (length(per_sample)) do.call(rbind, per_sample) else NULL,
       results = if (length(res)) do.call(rbind, res) else NULL,
       diagnostics = if (length(diag)) do.call(rbind, diag) else NULL,
       skipped = bind_rows(skipped))
}
