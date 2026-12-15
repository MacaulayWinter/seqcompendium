# loo.R: leave-one-out on every lead (design section 6, X03; CLAUDE.md D29a).
#
# A lead is refitted by its own method with each study sample of its
# comparison left out in turn. It is unstable if its effect changes sign, or
# if its p-value rises past the point where its q would leave R-FDR, the
# other results held fixed. The
# result names the sample. Non-leads are not refitted. (The bound is the
# Benjamini-Hochberg line, CLAUDE.md D30.)

loo_verdict <- function(effect, p, worst, rows) {
  # rows: data.frame(sample, effect, p) for each sample left out
  rows <- rows[is.finite(rows$p) & is.finite(rows$effect), , drop = FALSE]
  if (!nrow(rows)) return("not run: no refit could be made")
  flip <- rows$sample[sign(rows$effect) != sign(effect)]
  rise <- rows$sample[rows$p > worst]
  if (length(flip)) return(sprintf("no: depends on sample %s (the effect changes sign without it)", flip[1]))
  if (length(rise)) return(sprintf("no: depends on sample %s (without it p = %.3g, above %.3g)", rise[1], max(rows$p[rows$sample == rise[1]]), worst))
  "yes"
}

# The p-value up to which a lead stays a lead with the other results held
# fixed: Benjamini-Hochberg rejects every p at or below R-FDR x k / m, where
# k is the family's number of leads and m its number of tests (CLAUDE.md D30).
family_worst <- function(r, by) {
  key <- do.call(paste, c(r[by], sep = "\r"))
  k <- tapply(r$status == "lead", key, sum); m <- tapply(is.finite(r$p), key, sum)
  unname((rule("R-FDR") * k / m)[key])
}

drop_sample <- function(u, s) { u$ref_samples <- setdiff(u$ref_samples, s); u$level_samples <- setdiff(u$level_samples, s); u }

find_unit <- function(units, x) {
  for (u in units) if (isTRUE(u$testable) && u$layer == x$layer && u$predictor == x$predictor && identical(u$contrast, x$contrast) &&
                       u$timepoint == x$timepoint && u$block == x$block) return(u)
  NULL
}

# ---- running the refits (V-E10c, validation/PREREGISTRATION.md section 15) ----------------------------------------
#
# A task is one refit job for one left-out sample. Its result depends only on its inputs and its own fixed seed (every
# refit below sets its seed or draws no random number). Results are joined in task order, never in finishing order.
# Notes about caught errors are held in the task and written by the parent in task order, so provenance/errors.csv is the
# same for any number of cores. A refit that stops with an error stops the stage at the first such task in task order,
# with the same condition, at any number of cores. Each stage leaves the random stream as it found it. At cores = 1 the
# tasks run one after another in this process and stop at the first error, as the loops did before.
#
# Fitting methods for which V-E10c shows no coverage (section 15.3, "not shown") stay at one core: a snapshot Q4
# comparison whose leads include one runs its refits in this process.
LOO_NOT_SHOWN <- c("D04", "D17")

loo_run <- function(tasks, fn, cores = 1L, label = "leave-one-out", serial = rep(FALSE, length(tasks))) {
  n <- length(tasks); if (!n) return(list())
  had <- exists(".Random.seed", globalenv(), inherits = FALSE); old <- if (had) get(".Random.seed", globalenv())
  on.exit(if (had) assign(".Random.seed", old, globalenv()) else if (exists(".Random.seed", globalenv(), inherits = FALSE)) rm(".Random.seed", envir = globalenv()), add = TRUE)
  one <- function(t) {
    outer <- .errors$held; .errors$held <- list(); on.exit(.errors$held <- outer)
    v <- tryCatch(list(value = fn(t)), error = function(e) list(error = e))
    c(v, list(notes = .errors$held))
  }
  settle <- function(r) { errors_replay(r$notes); if (!is.null(r$error)) stop(r$error) }
  # The stage's log entry (par_log_add, R/parallel.R) also says how many tasks there were and how many went to workers.
  say_tasks <- function(handed) { e <- .par_log[[label]]; if (!is.null(e)) { e$reason <- sprintf("%s; %d tasks, %d handed to workers", e$reason, n, handed); assign(label, e, envir = .par_log) } }
  if (cores == 1L) {
    par_log_add(label, 1L, 1L, "you asked for 1; using 1 (as asked)"); say_tasks(0L)
    return(lapply(tasks, function(t) { r <- one(t); settle(r); r$value }))
  }
  res <- vector("list", n); p <- which(!serial)
  if (length(p)) res[p] <- tryCatch(par_map(tasks[p], one, cores, label),
    seqcompendium_stop = function(e) stop_engine(sub("simulated data sets", "leave-one-out refits", conditionMessage(e), fixed = TRUE)))
  if (length(p)) say_tasks(if (.par_log[[label]]$workers_used > 1L) length(p) - 1L else 0L)   # the first task runs alone in this process
  for (k in which(serial)) res[k] <- list(one(tasks[[k]]))
  lapply(res, function(r) { settle(r); r$value })
}

# Tasks with the position of the lead (or comparison) they belong to, so a stage can regroup the results.
loo_tasks <- function() { e <- new.env(); e$tasks <- list(); e$owner <- list(); e$serial <- logical(0)
  e$add <- function(task, owner, serial = FALSE) { e$tasks[[length(e$tasks) + 1L]] <- task; e$owner[[length(e$owner) + 1L]] <- owner; e$serial <- c(e$serial, serial) }
  e }

# ---- snapshot questions ------------------------------------------------------

loo_q2_snapshot <- function(r, units, per_sample, des) {
  if (is.null(r) || !nrow(r)) return(r)
  r$loo_stable <- "not needed (not a lead)"
  if (is.null(r) || !any(r$status == "lead")) return(r)
  worst <- family_worst(r, c("layer", "predictor", "contrast", "timepoint", "block"))
  for (i in which(r$status == "lead")) {
    x <- r[i, ]; u <- find_unit(units, x); if (is.null(u)) { r$loo_stable[i] <- "not run: comparison not found"; next }
    ps <- per_sample[per_sample$layer == x$layer & per_sample$q_order == x$q_order, ]
    rows <- do.call(rbind, lapply(c(u$ref_samples, u$level_samples), function(s) {
      a <- ps$hill[match(setdiff(u$ref_samples, s), ps$sample)]; b <- ps$hill[match(setdiff(u$level_samples, s), ps$sample)]
      if (x$method_id == "K02") return(data.frame(sample = s, effect = mean(b) - mean(a), p = suppressWarnings(stats::wilcox.test(b, a)$p.value)))
      if (x$method_id == "A02lm") {
        sa <- setdiff(u$ref_samples, s); sb <- setdiff(u$level_samples, s); gg <- factor(rep(c(u$reference, u$level), c(length(sa), length(sb))), levels = c(u$reference, u$level))
        adj <- adjustment_for(c(sa, sb), des, x$predictor, stats::model.matrix(~ gg))
        f <- stats::lm(stats::as.formula(paste("h ~", cov_terms(adj$cov), "gg")), data.frame(h = c(a, b), if (!is.null(adj$cov)) adj$cov, gg = gg))
        co <- summary(f)$coefficients; k <- paste0("gg", u$level); return(data.frame(sample = s, effect = co[k, 1], p = co[k, 4]))
      }
      t <- tryCatch(stats::t.test(b, a), error = function(e) NULL)
      data.frame(sample = s, effect = mean(b) - mean(a), p = if (is.null(t)) NA else t$p.value)
    }))
    r$loo_stable[i] <- loo_verdict(x$effect, x$p, worst[i], rows)
  }
  r
}

loo_q3 <- function(r, units, layers, des, cores = 1L) {
  if (is.null(r) || !nrow(r)) return(r)
  r$loo_stable <- "not needed (not a lead)"
  if (is.null(r) || !any(r$status == "lead")) return(r)
  worst <- family_worst(r, c("layer", "predictor", "timepoint", "block"))
  tk <- loo_tasks()
  for (i in which(r$status == "lead")) {
    x <- r[i, ]; u <- find_unit(units, x); if (is.null(u)) next
    for (s in c(u$ref_samples, u$level_samples)) tk$add(list(x = x, u = u, s = s), i)
  }
  done <- loo_run(tk$tasks, function(t) loo_q3_refit(t$x, t$u, t$s, layers, des), cores, "leave-one-out Q3")
  own <- unlist(tk$owner)
  for (i in unique(own)) { x <- r[i, ]; r$loo_stable[i] <- loo_verdict(x$effect, x$p, worst[i], do.call(rbind, done[own == i])) }
  r
}

# One lead's refit of Q3 without sample s: one row (sample, effect, p).
loo_q3_refit <- function(x, u, s, layers, des) {
  ud <- unit_data(drop_sample(u, s), layers[[u$layer]], des); m <- ud$m[, colSums(ud$m) > 0, drop = FALSE]
  dat <- if (is.null(ud$cov)) data.frame(g = ud$g) else data.frame(ud$cov, g = ud$g)
  if (x$primary == "B14 mvabund") {
    set.seed(seed_for(33)); dat$Y <- mvabund::mvabund(round(m))
    fit <- mvabund::manyglm(stats::as.formula(paste("Y ~", cov_terms(ud$cov), "g")), data = dat, family = "negative.binomial", offset = log(offset_of(ud)))
    a <- mvabund::anova.manyglm(fit, nBoot = rule("R-BOOT"), resamp = "pit.trap", test = "LR", show.time = "none"); k <- nrow(a$table)
    return(data.frame(sample = s, effect = a$table[k, "Dev"], p = a$table[k, "Pr(>Dev)"]))
  }
  d <- composition_distance(m)
  if (is.null(d)) return(data.frame(sample = s, effect = NA_real_, p = NA_real_))   # fewer than 3 features left without this sample
  set.seed(seed_for(31)); pm <- vegan::adonis2(stats::as.formula(paste("d ~", cov_terms(ud$cov), "g")), data = dat, permutations = rule("R-PERM"), by = "margin")
  data.frame(sample = s, effect = pm["g", "R2"], p = pm["g", "Pr(>F)"])
}

# Q4 (snapshot): the lead's own method refitted without each sample. Methods
# that fit all features at once are refitted once per left-out sample for all
# of a comparison's leads together.
loo_q4_snapshot <- function(r, units, layers, des, cores = 1L) {
  if (is.null(r) || !nrow(r)) return(r)
  r$loo_stable <- "not needed (not a lead)"
  if (is.null(r) || !any(r$status == "lead")) return(r)
  worst <- family_worst(r, c("layer", "predictor", "contrast", "timepoint", "block"))
  key <- paste(r$layer, r$predictor, r$contrast, r$timepoint, r$block)
  tk <- loo_tasks(); idxs <- list()
  for (k in unique(key[r$status == "lead"])) {
    idx <- which(key == k & r$status == "lead"); x <- r[idx[1], ]
    u <- find_unit(units, x); if (is.null(u)) next
    ids <- unique(r$method_id[idx]); fi <- lapply(stats::setNames(ids, ids), function(id) r$feature[idx][r$method_id[idx] == id])
    idxs[[k]] <- idx
    for (s in c(u$ref_samples, u$level_samples)) tk$add(list(u = u, s = s, ids = ids, fi = fi, feats = r$feature[key == k]), k, serial = any(ids %in% LOO_NOT_SHOWN))
  }
  done <- loo_run(tk$tasks, function(t) loo_q4_refit(t$u, t$s, t$ids, t$fi, t$feats, layers, des), cores, "leave-one-out Q4", tk$serial)
  own <- unlist(tk$owner)
  for (k in names(idxs)) {
    idx <- idxs[[k]]; per <- do.call(rbind, done[own == k])
    for (i in idx) r$loo_stable[i] <- loo_verdict(r$effect[i], r$p[i], worst[i], if (is.null(per)) data.frame(sample = character(0), effect = numeric(0), p = numeric(0)) else per[per$feature == r$feature[i], ])
  }
  r
}

# One comparison's leads refitted without sample s, by each of their methods: rows (sample, feature, effect, p), or NULL.
loo_q4_refit <- function(u, s, ids, fi, feats, layers, des) {
  ud <- unit_data(drop_sample(u, s), layers[[u$layer]], des); out <- list()
  for (id in ids) {
    res <- if (id %in% names(FITS)) tryCatch(suppressMessages(suppressWarnings(FITS[[id]](ud, feats))), error = function(e) NULL)
           else do.call(rbind, lapply(fi[[id]], function(f) tryCatch(switch(id, R02 = fit_zinb(ud, f), K04 = fit_perm_clr(ud, f), K01 = fit_welch_clr(ud, f)), error = function(e) NULL)))
    if (!is.null(res)) out[[id]] <- cbind(sample = s, res[res$feature %in% fi[[id]], c("feature", "effect", "p")])
  }
  do.call(rbind, out)
}

# Q5: logistic regression (Firth for G06) refitted without each sample. The
# comparison's data are the same for all of its leads, so they are built once
# per left-out sample and every lead is refitted on them (CLAUDE.md D71).
loo_q5 <- function(r, units, layers, des) {
  if (is.null(r) || !nrow(r)) return(r)
  r$loo_stable <- "not needed (not a lead)"
  if (is.null(r) || !any(r$status == "lead")) return(r)
  worst <- family_worst(r, c("layer", "predictor", "contrast", "timepoint", "block"))
  key <- paste(r$layer, r$predictor, r$contrast, r$timepoint, r$block, sep = "\r")
  for (k in unique(key[r$status == "lead"])) {
    idx <- which(key == k & r$status == "lead"); u <- find_unit(units, r[idx[1], ]); if (is.null(u)) next
    samples <- c(u$ref_samples, u$level_samples)
    effect <- p <- matrix(NA_real_, length(samples), length(idx))
    for (a in seq_along(samples)) {
      ud <- unit_data(drop_sample(u, samples[a]), layers[[u$layer]], des)
      for (b in seq_along(idx)) {
        v <- loo_q5_refit(ud, r$feature[idx[b]], r$method_id[idx[b]], u$level)
        effect[a, b] <- v[1]; p[a, b] <- v[2]
      }
    }
    for (b in seq_along(idx)) { i <- idx[b]
      r$loo_stable[i] <- loo_verdict(r$effect[i], r$p[i], worst[i], data.frame(sample = samples, effect = effect[, b], p = p[, b])) }
  }
  r
}

# One lead's refit on one left-out sample's data: c(effect, p), NA where the
# feature's presence no longer varies.
loo_q5_refit <- function(ud, feature, method_id, level) {
  y <- as.integer(ud$m[, feature] > 0)
  dat <- if (is.null(ud$cov)) data.frame(y = y, g = ud$g) else data.frame(y = y, ud$cov, g = ud$g)
  fml <- stats::as.formula(paste("y ~", cov_terms(ud$cov), "g")); k <- paste0("g", level)
  if (length(unique(y)) < 2) return(c(NA_real_, NA_real_))
  if (method_id == "G06") { j <- which(colnames(stats::model.matrix(fml, dat)) == k); f <- logistf::logistf(fml, data = dat, plconf = j)
    return(unname(c(f$coefficients[j], f$prob[j]))) }
  co <- summary(suppressWarnings(stats::glm(fml, data = dat, family = stats::binomial())))$coefficients
  unname(c(co[k, 1], co[k, 4]))
}

# Q7 (snapshot): Q4's final method refitted without each sample, the same
# signed z-scores, fgsea again.
loo_q7 <- function(r, units, layers, des, q4, long) {
  if (is.null(r) || !nrow(r)) return(r)
  r$loo_stable <- "not needed (not a lead)"
  if (is.null(r) || !any(r$status == "lead")) return(r)
  if (long) { r$loo_stable[r$status == "lead"] <- "not run: in a longitudinal design this needs every feature's mixed model refitted for each left-out sample"; return(r) }
  worst <- family_worst(r, c("layer", "predictor", "contrast", "timepoint", "block", "set_column"))
  for (i in which(r$status == "lead")) {
    x <- r[i, ]; u <- find_unit(units, x); if (is.null(u)) next
    q4u <- q4$results[q4$results$layer == x$layer & q4$results$predictor == x$predictor & q4$results$contrast == x$contrast &
                      q4$results$timepoint == x$timepoint & q4$results$block == x$block, ]
    id <- names(sort(table(q4u$method_id), decreasing = TRUE))[1]
    if (!id %in% names(FITS)) { r$loo_stable[i] <- "not run: Q4 used a fallback for most features here"; next }
    L <- layers[[x$layer]]; fs <- L$features
    rows <- do.call(rbind, lapply(c(u$ref_samples, u$level_samples), function(s) {
      ud <- unit_data(drop_sample(u, s), L, des)
      res <- tryCatch(suppressMessages(suppressWarnings(FITS[[id]](ud, q4u$feature))), error = function(e) NULL)
      if (is.null(res)) return(data.frame(sample = s, effect = NA, p = NA))
      z <- stats::setNames(sign(res$effect) * stats::qnorm(pmax(res$p, 1e-300) / 2, lower.tail = FALSE), res$feature); z <- z[is.finite(z)]
      sets <- split(fs$feature[match(names(z), fs$feature)], fs[[x$set_column]][match(names(z), fs$feature)])
      set.seed(seed_for(71))
      fg <- suppressWarnings(fgsea::fgsea(pathways = sets[x$feature], stats = sort(z + seq_along(z) * 1e-10, decreasing = TRUE), minSize = 2, maxSize = 1000, eps = 0, nproc = 1))
      data.frame(sample = s, effect = if (nrow(fg)) fg$NES[1] else NA, p = if (nrow(fg)) fg$pval[1] else NA)
    }))
    r$loo_stable[i] <- loo_verdict(x$effect, x$p, worst[i], rows)
  }
  r
}

# ---- longitudinal questions ----------------------------------------------------

lu_minus <- function(lu, s) { k <- lu$samples != s
  list(layer = lu$layer, predictor = lu$predictor, block = lu$block, samples = lu$samples[k], g = droplevels(lu$g[k]),
       time = droplevels(lu$time[k]), subject = droplevels(lu$subject[k])) }
find_lu <- function(lus, x) { for (lu in lus) if (lu$layer == x$layer && lu$predictor == x$predictor && lu$block == x$block) return(lu); NULL }

# One mixed-model coefficient for one feature (or the Hill numbers) without sample s.
long_refit <- function(lu, s, y, coef, des, family = c("lmer", "nb", "zinb"), den = NULL, param = c("A", "B")) {
  family <- match.arg(family); param <- match.arg(param)
  l2 <- lu_minus(lu, s); k <- lu$samples != s
  adj <- long_cov(l2, des); ct <- cov_terms(adj$cov)
  d <- data.frame(y = y[k], time = l2$time, g = l2$g, subject = l2$subject); if (!is.null(adj$cov)) d <- cbind(d, adj$cov)
  rhs <- if (param == "A") "time + time:g" else "g + g:time"
  if (family == "lmer") {
    f <- tryCatch(suppressMessages(lmerTest::lmer(stats::as.formula(paste("y ~", ct, rhs, "+ (1 | subject)")), d)), error = function(e) NULL)
    co <- if (is.null(f)) NULL else summary(f)$coefficients
    if (is.null(co) || !coef %in% rownames(co)) return(c(effect = NA, p = NA))
    return(c(effect = co[coef, "Estimate"], p = co[coef, "Pr(>|t|)"]))
  }
  d$off <- log(den[k])
  co <- glmm_coefs(fit_glmm_nb(d, stats::as.formula(paste("y ~", ct, rhs, "+ offset(off) + (1 | subject)")), zi = family == "zinb"))
  if (is.null(co) || !coef %in% rownames(co)) return(c(effect = NA, p = NA))
  c(effect = co[coef, 1] / log(2), p = co[coef, ncol(co)])
}

loo_long <- function(r, lus, layers, des, q2_per_sample, kind = c("q2", "q4", "q6a", "q6f"), cores = 1L) {
  kind <- match.arg(kind)
  if (is.null(r) || !nrow(r)) return(r)
  r$loo_stable <- "not needed (not a lead)"
  if (is.null(r) || !any(r$status == "lead")) return(r)
  by <- if (kind %in% c("q2", "q4")) c("layer", "predictor", "contrast", "timepoint", "block") else c("layer", "predictor", "group", "change", "block")
  worst <- family_worst(r, by)
  tk <- loo_tasks()
  for (i in which(r$status == "lead")) {
    x <- r[i, ]; lu <- find_lu(lus, x); if (is.null(lu)) next
    param <- if (kind %in% c("q2", "q4")) "A" else "B"
    coef <- if (param == "A") sprintf("time%s:g%s", x$timepoint, sub(" vs .*$", "", x$contrast)) else sprintf("g%s:time%s", x$group, sub(" vs .*$", "", x$change))
    if (kind %in% c("q2", "q6a")) {
      ps <- q2_per_sample[q2_per_sample$layer == x$layer & q2_per_sample$q_order == x$q_order, ]
      y <- ps$hill[match(lu$samples, ps$sample)]; fam <- "lmer"; den <- NULL
      if (!x$method_id %in% c("L01")) { r$loo_stable[i] <- "not run: this result came from a fallback test"; next }
    } else {
      L <- layers[[x$layer]]
      if (long_den_unusable(L, lu$samples)) { r$loo_stable[i] <- paste("not run:", LONG_DEN_REASON); next }
      m <- round(wide(L, lu$samples)[lu$samples, , drop = FALSE]); y <- m[, x$feature]
      den <- if (!is.null(L$spec$denominators)) long_den(L, lu$samples) else rowSums(m)
      fam <- switch(x$method_id, L02 = "nb", R02mm = "zinb", NA)
      if (is.na(fam)) { r$loo_stable[i] <- sprintf("not run: leave-one-out for %s is built for the mixed models only", x$method_id); next }
    }
    for (s in lu$samples) tk$add(list(lu = lu, s = s, y = y, coef = coef, fam = fam, den = den, param = param), i)
  }
  label <- switch(kind, q2 = "leave-one-out Q2 (longitudinal)", q4 = "leave-one-out Q4 (longitudinal)", q6a = "leave-one-out Q6 diversity", q6f = "leave-one-out Q6 features")
  done <- loo_run(tk$tasks, function(t) { v <- long_refit(t$lu, t$s, t$y, t$coef, des, t$fam, t$den, t$param); data.frame(sample = t$s, effect = v[["effect"]], p = v[["p"]]) }, cores, label)
  own <- unlist(tk$owner)
  for (i in unique(own)) { x <- r[i, ]; r$loo_stable[i] <- loo_verdict(x$effect, x$p, worst[i], do.call(rbind, done[own == i])) }
  r
}

loo_q6_composition <- function(r, lus, layers, cores = 1L) {
  if (is.null(r) || !nrow(r)) return(r)
  r$loo_stable <- "not needed (not a lead)"
  if (is.null(r) || !any(r$status == "lead")) return(r)
  worst <- family_worst(r, c("layer", "predictor", "group", "block"))
  tk <- loo_tasks()
  for (i in which(r$status == "lead")) {
    x <- r[i, ]; lu <- find_lu(lus, x); if (is.null(lu)) next
    t <- sub(" vs .*$", "", x$change)
    for (s in lu$samples[lu$g == x$group & lu$time %in% c(levels(lu$time)[1], t)]) tk$add(list(lu = lu, s = s, group = x$group, change = x$change), i)
  }
  done <- loo_run(tk$tasks, function(t) {
    q <- q6_composition(list(lu_minus(t$lu, t$s)), layers, only = list(group = t$group, change = t$change))
    data.frame(sample = t$s, effect = if (is.null(q) || !nrow(q)) NA else q$effect, p = if (is.null(q) || !nrow(q)) NA else q$p)
  }, cores, "leave-one-out Q6 composition")
  own <- unlist(tk$owner)
  for (i in unique(own)) { x <- r[i, ]; r$loo_stable[i] <- loo_verdict(x$effect, x$p, worst[i], do.call(rbind, done[own == i])) }
  r
}
