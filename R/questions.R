# questions.R: Q0, Q3, Q5 and Q7 (design sections 5.2 and 6), and the Q2
# agreement set. S1 counts, each timepoint and block on its own.

# Row-binds tables that may differ in columns (one comparison can take a
# fallback with extra columns); a missing column is NA (CLAUDE.md D38).
bind_rows <- function(l) {
  l <- Filter(Negate(is.null), l); if (!length(l)) return(NULL)
  cols <- unique(unlist(lapply(l, names)))
  do.call(rbind, lapply(l, function(x) { for (k in setdiff(cols, names(x))) x[[k]] <- NA; x[cols] }))
}

# Q0: which features look like contaminants? decontam's prevalence method,
# negative controls (F8) against study samples. Flagged features are never
# removed (C24): they carry a flag, and their leads cannot reach tier 1.
# A negative control whose counts are all zero is a clean blank: it was left out of the layer with the other empty
# samples (D49), and is put back here only, as a row of zeros (E2). Controls stay out of every other question.
declared_negatives <- function(des) des$controls$sample[grepl("^negative_", des$controls$kind)]
# A usable negative control of a layer is a declared one with data in it, or one left out for a total of 0.
q0_negatives <- function(L, neg) list(present = intersect(neg, unique(L$data$sample)), empty = intersect(neg, L$empty))

q0_contaminants <- function(layers, des) {
  neg <- declared_negatives(des)
  if (!length(neg)) return(NULL)
  bind_rows(lapply(names(layers), function(nm) {
    L <- layers[[nm]]
    if (L$spec$unit != "count") return(NULL)
    n <- q0_negatives(L, neg)
    if (!length(n$present) && !length(n$empty)) return(NULL)   # said by q0_notes
    s <- c(des$study$sample, neg)
    m <- wide(L, s); m <- m[intersect(s, rownames(m)), , drop = FALSE]
    if (length(n$empty)) m <- rbind(m, matrix(0, length(n$empty), ncol(m), dimnames = list(n$empty, colnames(m))))
    is_neg <- rownames(m) %in% neg
    # decontam leaves out any sample whose total is 0, so a row of zeros would never reach its test. Each empty blank
    # therefore gets a count in one extra column that no other row has, and that column's result is thrown away. The
    # prevalence method looks only at presence, feature by feature, so no real feature's result depends on the column.
    tab <- if (length(n$empty)) cbind(m, .empty_blank = as.numeric(rownames(m) %in% n$empty)) else m
    x <- suppressWarnings(decontam::isContaminant(tab, neg = is_neg, method = "prevalence", threshold = 0.1))
    x <- x[seq_len(ncol(m)), , drop = FALSE]
    data.frame(layer = nm, feature = rownames(x), prevalence_in_negatives = colMeans(m[is_neg, , drop = FALSE] > 0),
               prevalence_in_study_samples = colMeans(m[!is_neg, , drop = FALSE] > 0), decontam_score = x$p,
               possible_contaminant = x$contaminant %in% TRUE, row.names = NULL)
  }))
}

# What Q0 has to say about each count layer's blanks (E2): how many empty ones were kept, and the reason where no usable
# one remains. NULL when no negative control is declared (the leads and report say that themselves).
q0_notes <- function(layers, des) {
  neg <- declared_negatives(des)
  if (!length(neg)) return(NULL)
  bind_rows(lapply(names(layers), function(nm) {
    L <- layers[[nm]]
    if (L$spec$unit != "count") return(NULL)
    n <- q0_negatives(L, neg)
    data.frame(layer = nm, empty_kept = length(n$empty), reason = if (length(n$present) || length(n$empty)) NA_character_ else
      sprintf("no usable negative control in layer `%s`: none of the %d declared negative control(s) has data in it, so contaminants cannot be checked", nm, length(neg)))
  }))
}
clean_blanks_text <- function(n) sprintf("%d negative control(s) had no counts in the supplied table and were counted as clean blanks", n)

Q3_NO_ORDINATION <- "Q3 ordination (picture) skipped"

# Q3: does overall composition differ? PERMANOVA on robust Aitchison
# distance, always with betadisper. When spread differs and groups are
# unbalanced, location and spread cannot be separated, and mvabund is the
# primary (design section 6).
q3_composition <- function(units, layers, des = NULL) {
  res <- list(); agr <- list(); ord <- list(); notes <- list()
  for (i in seq_along(units)) {
    u <- units[[i]]; key <- unit_key(u); L <- layers[[u$layer]]
    if (L$spec$unit != "count") { notes[[i]] <- cbind(key, reason = sprintf("Q3 for unit %s is built at milestone E8", L$spec$unit)); next }
    if (!u$testable) { notes[[i]] <- cbind(key, reason = u$reason); next }
    ud <- unit_data(u, L, des); m <- ud$m[, colSums(ud$m) > 0, drop = FALSE]; g <- ud$g
    if (ncol(m) < MIN_COMPOSITION_FEATURES) { notes[[i]] <- cbind(key, reason = COMPOSITION_REASON); next }
    dat <- if (is.null(ud$cov)) data.frame(g = g) else data.frame(ud$cov, g = g)
    fml <- function(lhs) stats::as.formula(paste(lhs, "~", cov_terms(ud$cov), "g"))
    d <- composition_distance(m)
    if (is.null(d)) { notes[[i]] <- cbind(key, reason = COMPOSITION_FAILED_REASON); next }
    # by = "margin": the g row is adjusted for the covariates (D24).
    set.seed(seed_for(31)); pm <- vegan::adonis2(fml("d"), data = dat, permutations = rule("R-PERM"), by = "margin")
    pm <- pm[rownames(pm) == "g", , drop = FALSE]
    bd <- vegan::betadisper(d, g)
    set.seed(seed_for(32)); bp <- vegan::permutest(bd, permutations = rule("R-PERM"))$tab[1, "Pr(>F)"]
    n <- table(g); unbalanced <- max(n) / min(n) > rule("R-UNBAL"); spread <- bp < rule("R-DIAGP")
    # mvabund takes the denominators as its offset: with an unusable one it is not run (W93); PERMANOVA does not use them.
    bad_den <- den_unusable(ud$den)
    mv <- if (bad_den) c(stat = NA_real_, p = NA_real_) else tryCatch({
      set.seed(seed_for(33))
      Y <- mvabund::mvabund(round(m)); dat2 <- dat; dat2$Y <- Y; off <- log(offset_of(ud))
      fit <- mvabund::manyglm(fml("Y"), data = dat2, family = "negative.binomial", offset = off)
      a <- mvabund::anova.manyglm(fit, nBoot = rule("R-BOOT"), resamp = "pit.trap", test = "LR", show.time = "none")
      k <- nrow(a$table)   # g is the last term, so its row is adjusted for the covariates
      c(stat = a$table[k, "Dev"], p = a$table[k, "Pr(>Dev)"])
    }, error = caught("Q3 mvabund", sprintf("%s, %s, timepoint %s, block %s", u$layer, u$contrast, u$timepoint, u$block), value = c(stat = NA, p = NA)))
    # betadisper has no p-value when every distance is zero: spread is then not
    # shown to differ, so PERMANOVA stays the primary.
    primary_mv <- isTRUE(spread && unbalanced)
    if (primary_mv && bad_den) { notes[[i]] <- cbind(key, reason = paste0("Q3 is not testable: location and spread cannot be separated here, which needs mvabund, and mvabund needs the denominators. ", den_reason(ud$den, ud$samples))); next }
    res[[i]] <- cbind(key, permanova_r2 = pm$R2[1], permanova_F = pm$F[1], permanova_p = pm[["Pr(>F)"]][1],
                      betadisper_p = bp, group_sizes = paste(sprintf("%s=%d", names(n), as.vector(n)), collapse = "; "),
                      unbalanced = unbalanced, spread_differs = spread,
                      primary = if (primary_mv) "B14 mvabund" else "B06 PERMANOVA",
                      method_role = if (primary_mv) "fallback: spread differs and groups are unbalanced" else "default",
                      p = if (primary_mv) mv[["p"]] else pm[["Pr(>F)"]][1], effect = if (primary_mv) mv[["stat"]] else pm$R2[1],
                      effect_unit = if (primary_mv) "mvabund likelihood-ratio deviance" else "PERMANOVA R-squared",
                      caveat = if (primary_mv) sprintf("location and spread cannot be separated (betadisper differs and groups are unbalanced), so mvabund is the primary; betadisper fires by chance in about %.0f%% of comparisons whose spread is really equal, so this is a precaution, not proof that spread differs", 100 * rule("R-DIAGP")) else "",
                      n_reference = length(u$ref_samples), n_level = length(u$level_samples), adjusted_for = ud$adjusted_for)
    # Agreement: Bray-Curtis on rarefied counts (C12), mvabund. Describe only: ANOSIM, SIMPER.
    set.seed(seed_for(34)); rr <- vegan::rrarefy(round(m), min(rowSums(round(m))))
    dbc <- vegan::vegdist(rr, "bray")
    set.seed(seed_for(35)); bc <- vegan::adonis2(fml("dbc"), data = dat, permutations = rule("R-PERM"), by = "margin"); bc <- bc[rownames(bc) == "g", , drop = FALSE]
    set.seed(seed_for(36)); an <- vegan::anosim(d, g, permutations = rule("R-PERM"))
    sp <- summary(vegan::simper(m, g, permutations = 0))[[1]]
    agr[[i]] <- rbind(cbind(key, method_id = "B01", role = "agreement", stat = bc$R2[1], p = bc[["Pr(>F)"]][1], note = "Bray-Curtis on rarefied counts"),
                      cbind(key, method_id = "B14", role = if (primary_mv) "primary" else "agreement", stat = mv[["stat"]], p = mv[["p"]], note = if (bad_den) paste("mvabund not run:", LONG_DEN_REASON) else "mvabund LR test"),
                      cbind(key, method_id = "B06", role = if (primary_mv) "agreement" else "primary", stat = pm$R2[1], p = pm[["Pr(>F)"]][1], note = "PERMANOVA, robust Aitchison"),
                      cbind(key, method_id = "B09", role = "describe_only", stat = an$statistic, p = an$signif, note = "ANOSIM R; sensitive to spread"),
                      cbind(key, method_id = "B17", role = "describe_only", stat = NA, p = NA,
                            note = sprintf("SIMPER top contributors: %s (picks variable features, not differing ones)", paste(utils::head(rownames(sp), 3), collapse = ", "))))
    pc <- stats::cmdscale(d, k = 2, eig = TRUE); ev <- pc$eig; pos <- sum(ev[ev > 0])   # robust Aitchison need not be Euclidean
    if (!is.finite(bp)) res[[i]]$caveat <- paste(c(res[[i]]$caveat[nzchar(res[[i]]$caveat)], "spread could not be tested (betadisper gave no p-value)"), collapse = "; ")
    # The picture needs two axes. With fewer (for example, identical samples)
    # it is left out and the comparison's row says so.
    if (ncol(pc$points) < 2) {
      why <- if (all(d == 0)) "every distance between these samples is zero, so there is nothing to plot" else "the distances between these samples give fewer than the two axes it needs"
      res[[i]]$caveat <- paste(c(res[[i]]$caveat[nzchar(res[[i]]$caveat)], paste0(Q3_NO_ORDINATION, ": ", why)), collapse = "; ")
    } else ord[[i]] <- cbind(key, sample = rownames(m), group = as.character(g), axis1 = pc$points[, 1], axis2 = pc$points[, 2],
                             axis1_share = ev[1] / pos, axis2_share = ev[2] / pos, negative_eigen_share = sum(abs(ev[ev < 0])) / pos, row.names = NULL)
  }
  out <- bind_rows(res)
  if (!is.null(out)) {
    grp <- paste(out$layer, out$predictor, out$timepoint, out$block)
    out$q <- stats::ave(out$p, grp, FUN = function(p) stats::p.adjust(p, "BH"))
    out$status <- ifelse(!is.finite(out$q), "not_testable", ifelse(out$q <= rule("R-FDR"), "lead", "no_evidence"))
  }
  list(results = out, agreement = bind_rows(agr), ordination = bind_rows(ord), skipped = bind_rows(notes))
}

# Q5: which features differ in presence? Logistic regression per feature;
# Firth where separation occurs (a group all present or all absent). Fisher's
# exact test is the agreement method.
q5_presence <- function(units, layers, des = NULL) {
  res <- list(); agr <- list(); notes <- list()
  for (i in seq_along(units)) {
    u <- units[[i]]; key <- unit_key(u); L <- layers[[u$layer]]
    if (L$spec$unit != "count") { notes[[i]] <- cbind(key, reason = sprintf("Q5 for unit %s is built at milestone E8", L$spec$unit)); next }
    if (!u$testable) { notes[[i]] <- cbind(key, reason = u$reason); next }
    ud <- unit_data(u, L, des); g <- ud$g
    feats <- prevalent(ud$m, g)
    pres <- ud$m[, feats, drop = FALSE] > 0
    vary <- feats[colSums(pres) > 0 & colSums(pres) < nrow(pres)]
    if (!length(vary)) { notes[[i]] <- cbind(key, reason = "no feature varies in presence (each is present in every sample or in none)"); next }
    r <- do.call(rbind, lapply(vary, function(f) {
      y <- as.integer(pres[, f])
      dat <- if (is.null(ud$cov)) data.frame(y = y, g = g) else data.frame(y = y, ud$cov, g = g)
      fml <- stats::as.formula(paste("y ~", cov_terms(ud$cov), "g"))
      sep <- any(tapply(y, g, function(z) all(z == 0) || all(z == 1)))
      if (sep) {
        k <- which(colnames(stats::model.matrix(fml, dat)) == paste0("g", levels(g)[2]))
        fit <- logistf::logistf(fml, data = dat, plconf = k)
        data.frame(feature = f, effect = unname(fit$coefficients[k]), ci_low = unname(fit$ci.lower[k]), ci_high = unname(fit$ci.upper[k]),
                   p = unname(fit$prob[k]), method_id = "G06", method_role = "default (Firth: separation)", caveat = "separation: a group is all present or all absent, so Firth's correction was used")
      } else {
        fit <- stats::glm(fml, data = dat, family = stats::binomial())
        co <- summary(fit)$coefficients; k <- paste0("g", levels(g)[2])
        data.frame(feature = f, effect = co[k, 1], ci_low = co[k, 1] - 1.96 * co[k, 2], ci_high = co[k, 1] + 1.96 * co[k, 2],
                   p = co[k, 4], method_id = "R01", method_role = "default", caveat = "")
      }
    }))
    r$q <- stats::p.adjust(r$p, "BH")
    r$status <- ifelse(r$q <= rule("R-FDR"), "lead", "no_evidence")
    r$effect_unit <- "log odds ratio of presence"
    r$n_reference <- length(u$ref_samples); r$n_level <- length(u$level_samples); r$adjusted_for <- ud$adjusted_for
    res[[i]] <- cbind(key, r)
    fp <- vapply(vary, function(f) stats::fisher.test(table(g, factor(pres[, f], levels = c(FALSE, TRUE))))$p.value, 1)
    fd <- vapply(vary, function(f) sign(mean(pres[g == levels(g)[2], f]) - mean(pres[g == levels(g)[1], f])), 1)
    fq <- stats::p.adjust(fp, "BH")
    agr[[i]] <- cbind(key, feature = vary, method_id = "K03", effect = fd, p = fp, q = fq, call = fq <= rule("R-FDR"), note = "")
  }
  list(results = bind_rows(res), agreement = bind_rows(agr), skipped = bind_rows(notes))
}

# Q7: which feature sets shift together? Pre-ranked fgsea over each `set`
# column, ranked by Q4's signed z-scores; camera on CLR values agrees.
run_fgsea <- function(sets, stat) suppressWarnings(fgsea::fgsea(pathways = sets, stats = stat, minSize = 2, maxSize = 1000, eps = 0, nproc = 1))

# Q7 ranks by Q4's results. A snapshot comparison Q4 skipped for an unusable denominator says so here too, in the layers that have a set column (W93).
snapshot_den_q7 <- function(q4_skipped, layers) {
  if (is.null(q4_skipped) || !nrow(q4_skipped)) return(NULL)
  k <- startsWith(q4_skipped$reason, LONG_DEN_REASON) & vapply(q4_skipped$layer, function(l) any(unlist(layers[[l]]$spec$feature_columns) == "set"), TRUE)
  if (!any(k)) return(NULL)
  r <- q4_skipped[k, , drop = FALSE]; r$reason <- paste("Q7 ranks by the Q4 results, which could not be run:", r$reason); r
}

q7_sets <- function(for_q7, layers, screen_drop = list()) {
  res <- list(); agr <- list(); notes <- list()
  for (i in seq_along(for_q7)) {
    x <- for_q7[[i]]; u <- x$unit; key <- unit_key(u); L <- layers[[u$layer]]
    set_cols <- names(L$spec$feature_columns)[unlist(L$spec$feature_columns) == "set"]
    if (!length(set_cols)) { notes[[i]] <- cbind(key, reason = "the manifest declares no set column"); next }
    for (sc in set_cols) {
      fs <- L$features[match(names(x$stat), L$features$feature), ]
      sets <- split(fs$feature, fs[[sc]]); sets <- sets[lengths(sets) >= 2 & lengths(sets) < length(x$stat)]
      if (!length(sets)) { notes[[length(notes) + 1]] <- cbind(key, reason = sprintf("set column `%s` has no set of 2 or more features", sc)); next }
      set.seed(seed_for(71))
      fg <- run_fgsea(sets, sort(x$stat + seq_along(x$stat) * 1e-10, decreasing = TRUE))
      r <- data.frame(set_column = sc, feature = fg$pathway, effect = fg$NES, p = fg$pval, size = fg$size,
                      leading_edge = vapply(fg$leadingEdge, paste, "", collapse = "|"), method_id = "E02", method_role = "default")
      r$q <- stats::p.adjust(r$p, "BH")
      r$status <- ifelse(!is.finite(r$q), "not_testable", ifelse(r$q <= rule("R-FDR"), "lead", "no_evidence"))   # no p value for a set: not testable
      r$effect_unit <- "normalised enrichment score"
      r$n_reference <- length(u$ref_samples); r$n_level <- length(u$level_samples); r$adjusted_for <- x$ud$adjusted_for
      r <- add_screen_caveat(r, screen_drop[[screen_unit_key(u)]])
      res[[length(res) + 1]] <- cbind(key, r)
      z <- t(clr(x$ud$m)[, x$feats, drop = FALSE])
      idx <- lapply(sets, function(s) which(rownames(z) %in% s))
      cm <- limma::camera(z, idx, design = if (is.null(x$ud$cov)) stats::model.matrix(~ x$ud$g) else stats::model.matrix(stats::as.formula(paste("~", cov_terms(x$ud$cov), "g")), data.frame(x$ud$cov, g = x$ud$g)))
      cm <- cm[names(sets), , drop = FALSE]
      cq <- stats::p.adjust(cm$PValue, "BH")
      agr[[length(agr) + 1]] <- cbind(key, set_column = sc, feature = rownames(cm), method_id = "E03", effect = ifelse(cm$Direction == "Up", 1, -1),
                                      p = cm$PValue, q = cq, call = cq <= rule("R-FDR"), note = "")
    }
  }
  list(results = bind_rows(res), agreement = bind_rows(agr), skipped = bind_rows(notes))
}

ONE_FEATURE_NOTE <- "plug-in diversity comparison not run: the table has only one feature"

# Adds a note to the caveat of the Q2 results whose agreement comparison was not run.
note_one_feature <- function(res, a2) {
  if (is.null(res) || is.null(a2)) return(res)
  by <- c("layer", "predictor", "contrast", "timepoint", "block", "q_order")
  hit <- do.call(paste, c(res[by], sep = "\r")) %in% do.call(paste, c(a2[a2$note == ONE_FEATURE_NOTE, by], sep = "\r"))
  if (is.null(res$caveat)) res$caveat <- ""
  res$caveat[hit] <- ifelse(nzchar(res$caveat[hit] %||% ""), paste(res$caveat[hit], ONE_FEATURE_NOTE, sep = "; "), ONE_FEATURE_NOTE)
  res
}

# Q2 agreement set (design C12): plug-in Hill numbers on rarefied counts, compared with a Welch test; directions are
# on the Hill scale (higher = more diverse). DivNet (A04) was part of this set until the user's decision of 2026-12-09
# ("Leave marked unused"): it is no longer run, there is no option to turn it back on, and the rule R-DIVNETMAX and
# the catalogue row A04 stay, marked unused, so it can return after a seed-stability test.
q2_agreement <- function(units, layers, des = NULL) {
  out <- list()
  for (u in units) {
    if (!u$testable || layers[[u$layer]]$spec$unit != "count") next
    key <- unit_key(u); ud <- unit_data(u, layers[[u$layer]], des); m <- round(ud$m); g <- ud$g; a <- g == levels(g)[1]
    m <- m[rowSums(m) > 0, , drop = FALSE]; g <- g[rownames(ud$m) %in% rownames(m)]; a <- g == levels(g)[1]
    if (ncol(m) < 2L) {   # one feature: every sample has the same diversity, so there is nothing to compare; the rows say so
      for (qq in 0:2) out[[length(out) + 1]] <- cbind(key, q_order = qq, method_id = "A01", effect = NA_real_, p = NA_real_, note = ONE_FEATURE_NOTE)
      next
    }
    set.seed(seed_for(21)); rr <- vegan::rrarefy(m, min(rowSums(m)))
    h <- cbind(`0` = rowSums(rr > 0), `1` = exp(vegan::diversity(rr, "shannon")), `2` = vegan::diversity(rr, "invsimpson"))
    for (qq in 0:2) {
      t <- tryCatch(stats::t.test(h[!a, qq + 1], h[a, qq + 1]), error = function(e) NULL)
      out[[length(out) + 1]] <- cbind(key, q_order = qq, method_id = "A01", effect = mean(h[!a, qq + 1]) - mean(h[a, qq + 1]),
                                      p = if (is.null(t)) NA else t$p.value, note = "plug-in on rarefied counts, Welch test")
    }
  }
  r <- bind_rows(out)
  if (is.null(r)) return(NULL)
  grp <- paste(r$layer, r$predictor, r$contrast, r$timepoint, r$block, r$method_id)
  r$q <- stats::ave(r$p, grp, FUN = function(p) { q <- rep(NA_real_, length(p)); ok <- is.finite(p); q[ok] <- stats::p.adjust(p[ok], "BH"); q })
  r$call <- !is.na(r$q) & r$q <= rule("R-FDR")
  r
}
