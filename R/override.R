# override.R: checking the default Q4 method on simulated data from the
# study's own reference samples, and switching only if it fails
# (design section 5.3, choices C13 and C23; idea from nf-core/daamicrobiome
# and MIDASim, F6; CLAUDE.md D19).
#
# Nothing here sees the real data's group differences: the simulator is fitted
# to the reference samples only, and the planted differences are known.

Q4_CANDIDATES <- c("D01", "D09", "D06", "D04", "D17")

simrep <- function() getOption("seqcompendium.simrep", rule("R-SIMREP"))   # the option is a test hook only

# Provisional-result text (2026-12-17 simulator checks: the simulated data were about twice as variable as the real data they were
# made from). Text only: no method is changed. REMOVE this constant, its column in override.csv and its sentence in the report when the
# simulator repair has passed its own mark (W99).
SIM_PROVISIONAL <- "The simulated data used for this check were more variable than real data in our tests. Treat the method choice and the smallest detectable change as provisional."

# Features the check plants: 10% of the reference features, at least one; they are drawn from those present in at least half of the
# reference samples. A reference group with fewer such features than that cannot be checked (D60).
plant_need <- function(ref) max(1, round(0.1 * ncol(ref)))
n_common <- function(ref) sum(colMeans(ref > 0) >= 0.5)

# One simulated comparison at the real group sizes. Planted: 10% of the
# features present in at least half the reference samples, at fold change 2
# in the second group, on the absolute scale (shares shift by renormalising).
simulate_unit <- function(fit, base, libs, ratio, n1, n2, planted, seed, fc = 2) {
  set.seed(seed)
  n <- n1 + n2
  common <- which(colMeans(fit$ref > 0) >= 0.5)
  # sample.int on the positions: sample(x) of one number draws from 1:x, which would plant a feature that is not common.
  hit <- if (planted) sort(common[sample.int(length(common), plant_need(fit$ref))]) else integer(0)
  M <- matrix(base, n, length(base), byrow = TRUE)
  if (length(hit)) M[(n1 + 1):n, hit] <- M[(n1 + 1):n, hit] * fc
  M <- M / rowSums(M)
  lib <- sample(libs, n, replace = TRUE)
  # Only the simulator's two calls are caught: a data set it cannot make is returned as `failed` (its message), counted
  # by the caller as a failed fit and kept in errors.csv. Any other error still stops the run.
  sim <- tryCatch({
    mod <- suppressMessages(MIDASim::MIDASim.modify(fit$midas, lib.size = lib, individual.rel.abund = M))
    suppressMessages(MIDASim::MIDASim(mod))
  }, error = caught_error("override simulation (MIDASim)"))
  if (inherits(sim, "error")) return(list(failed = conditionMessage(sim)))
  m <- sim$sim_count; dimnames(m) <- list(sprintf("sim%02d", seq_len(n)), colnames(fit$ref))
  g <- factor(rep(c("reference", "level"), c(n1, n2)), levels = c("reference", "level"))
  den <- if (is.null(ratio)) NULL else rowSums(m) * sample(ratio, n, replace = TRUE)
  list(ud = list(m = m, g = g, den = den, lib = rowSums(m), samples = rownames(m)), truth = colnames(m)[hit])
}

NOT_SIMULATED <- "the data set could not be simulated: "

# Calibration of every candidate on one comparison.
calibrate_unit <- function(u, layer, ids, unit_index, cores = 1L) {
  ud <- unit_data(u, layer)
  # The whole comparison first, reference and other group alike: Q4 will not run it, so nothing is simulated or switched (W93).
  if (den_unusable(ud$den)) return(list(skipped = paste("not run:", den_reason(ud$den, ud$samples)), n_ref = length(u$ref_samples), den_bad = TRUE))
  ref <- round(ud$m[u$ref_samples, , drop = FALSE])
  if (nrow(ref) < rule("R-MINSIM"))
    return(list(skipped = sprintf("not run: reference group n = %d, fewer than %d (rule R-MINSIM)", nrow(ref), rule("R-MINSIM")), n_ref = nrow(ref)))
  ref <- ref[, colSums(ref) > 0, drop = FALSE]
  if (n_common(ref) < plant_need(ref))
    return(list(skipped = sprintf("not run: fewer than %d features present in half of the reference samples (%d found), so there are too few to plant 10%% of the features", plant_need(ref), n_common(ref)), n_ref = nrow(ref)))
  set.seed(seed_for(50))
  midas <- tryCatch(suppressMessages(MIDASim::MIDASim.setup(ref, mode = "parametric")), error = caught_message("override simulator fit", sprintf("%s, %s, timepoint %s, block %s", u$layer, u$contrast, u$timepoint, u$block)))
  if (is.character(midas)) return(list(skipped = sprintf("not run: the simulator could not be fitted to the reference samples (%s)", midas), n_ref = nrow(ref)))
  fit <- list(midas = midas, ref = ref)
  base <- colMeans(ref / rowSums(ref)); base <- pmax(base, 1e-8); base <- base / sum(base)
  ratio <- if (is.null(ud$den)) NULL else (ud$den / ud$lib)[seq_along(u$ref_samples)]
  R <- simrep()
  # One simulated data set per task; each sets its own seed (simulate_unit), so the result does not depend on the number of workers (V-E10b).
  one_rep_inner <- function(r) {
    rows <- list()
    planted <- r > R / 2
    seed <- seed_for(5000) + 1000L * unit_index + r
    sim <- simulate_unit(fit, base, rowSums(ref), ratio, length(u$ref_samples), length(u$level_samples), planted, seed = seed)
    if (!is.null(sim$failed)) return(lapply(Filter(function(id) !(id == "D01" && is.null(ratio)), ids), function(id)
      data.frame(method_id = id, rep = r, seed = seed, planted = planted, calls = NA, false_calls = NA, true_calls = NA, n_planted = NA,
                 fit = "failed", message = paste0(NOT_SIMULATED, sim$failed))))
    feats <- prevalent(sim$ud$m, sim$ud$g)
    for (id in ids) {
      if (id == "D01" && is.null(sim$ud$den)) next
      keep_message <- function(e) structure(list(message = conditionMessage(e)), class = "kept_error")
      res <- tryCatch(suppressMessages(suppressWarnings(FITS[[id]](sim$ud, fit_features(id, sim$ud$m, sim$ud$g, feats)))), error = keep_message)
      if (is.null(res) || inherits(res, "kept_error")) { rows[[length(rows) + 1]] <- data.frame(method_id = id, rep = r, seed = seed, planted = planted, calls = NA, false_calls = NA, true_calls = NA, n_planted = length(sim$truth), fit = "failed", message = if (is.null(res)) "the fit returned nothing" else res$message); next }
      ok <- is.finite(res$p); qq <- rep(NA_real_, nrow(res)); qq[ok] <- stats::p.adjust(res$p[ok], "BH")
      call <- res$feature[!is.na(qq) & qq <= rule("R-FDR")]
      rows[[length(rows) + 1]] <- data.frame(method_id = id, rep = r, seed = seed, planted = planted, calls = length(call),
                                             false_calls = sum(!call %in% sim$truth), true_calls = sum(call %in% sim$truth),
                                             n_planted = sum(sim$truth %in% feats), fit = "ok", message = "")
    }
    rows
  }
  one_rep <- function(r) errors_hold(one_rep_inner(r))
  tasks <- par_map(seq_len(R), one_rep, cores, "calibration loop")
  where <- sprintf("override calibration, %s, %s, timepoint %s, block %s", u$layer, u$contrast, u$timepoint, u$block)
  for (r in seq_along(tasks)) errors_replay(tasks[[r]]$notes, sprintf("%s, simulated data set %d", where, r))
  rows <- unlist(lapply(tasks, function(t) t$value), recursive = FALSE)
  per_rep <- do.call(rbind, rows)
  for (i in which(per_rep$fit != "ok")) note_error("override calibration fit", sprintf("%s, %s, timepoint %s, block %s, %s, simulated data set %d", u$layer, u$contrast, u$timepoint, u$block, per_rep$method_id[i], per_rep$rep[i]), per_rep$message[i])
  # Too few data sets simulated for any method to reach R-CALMIN fits: the check is not run.
  lost <- startsWith(per_rep$message, NOT_SIMULATED)
  made <- R - length(unique(per_rep$rep[lost]))
  if (made < calib_need(R))
    return(list(skipped = sprintf("not run: only %d of %d data sets could be simulated from the reference samples (at least %d needed, rule R-CALMIN): %s",
                                  made, R, calib_need(R), substring(per_rep$message[lost][1], nchar(NOT_SIMULATED) + 1)), n_ref = nrow(ref)))
  per_rep$message <- NULL   # per_dataset.csv keeps its columns; the messages are in provenance/errors.csv
  summ <- do.call(rbind, lapply(split(per_rep, per_rep$method_id), function(d) {
    ok <- d[d$fit == "ok", ]
    data.frame(method_id = d$method_id[1], datasets = nrow(d), failed_fits = sum(d$fit != "ok"),
               fdr = if (nrow(ok)) mean(ifelse(ok$calls > 0, ok$false_calls / ok$calls, 0)) else NA_real_,
               power = if (any(ok$planted & ok$n_planted > 0)) mean((ok$true_calls / ok$n_planted)[ok$planted & ok$n_planted > 0]) else NA_real_)
  }))
  list(summary = summ, per_rep = per_rep, n_ref = nrow(ref),
       sim = list(fit = fit, base = base, libs = rowSums(ref), ratio = ratio, n1 = length(u$ref_samples), n2 = length(u$level_samples)))
}

# Minimum detectable effect (CLAUDE.md D29c): the final method on R-SIMREP/2
# extra simulated data sets per fold change; the smallest fold change found
# with power >= 0.8, on the log2 scale.
MDE_FC <- c(1.5, 2, 3, 4, 8)
mde_unit <- function(sim, id, unit_index, cores = 1L) {
  nr <- max(1, simrep() %/% 2); J <- seq_along(MDE_FC)
  # One simulated data set per task, in fold-change then replicate order; each sets its own seed (V-E10b). A task returns a one-element list so that a missing power (NA) is a result, not a gap.
  tasks <- expand.grid(r = seq_len(nr), j = J)[, c("j", "r")]
  one_inner <- function(k) {
    j <- tasks$j[k]; r <- tasks$r[k]
    x <- simulate_unit(sim$fit, sim$base, sim$libs, sim$ratio, sim$n1, sim$n2, TRUE, seed = seed_for(9000) + 1000L * unit_index + 100L * j + r, fc = MDE_FC[j])
    if (!is.null(x$failed)) return(list(NA_real_, unsimulated = TRUE))
    feats <- prevalent(x$ud$m, x$ud$g); tr <- intersect(x$truth, feats); if (!length(tr)) return(list(NA_real_))
    res <- tryCatch(suppressMessages(suppressWarnings(FITS[[id]](x$ud, fit_features(id, x$ud$m, x$ud$g, feats)))), error = function(e) NULL); if (is.null(res)) return(list(NA_real_))
    ok <- is.finite(res$p); qq <- rep(NA_real_, nrow(res)); qq[ok] <- stats::p.adjust(res$p[ok], "BH")
    list(mean(tr %in% res$feature[!is.na(qq) & qq <= rule("R-FDR")]))
  }
  one <- function(k) { h <- errors_hold(one_inner(k)); list(h$value[[1]], h$notes, isTRUE(h$value$unsimulated)) }
  done <- par_map(seq_len(nrow(tasks)), one, cores, "minimum-detectable-effect loop")
  for (k in seq_along(done)) errors_replay(done[[k]][[2]], sprintf("minimum detectable effect, comparison %d, simulated data set %d", unit_index, k))
  vals <- vapply(done, function(z) z[[1]], 1)
  pw <- vapply(J, function(j) mean(vals[tasks$j == j], na.rm = TRUE), 1)
  hit <- which(is.finite(pw) & pw >= 0.8)
  # No minimum effect if any fold change has fewer than half its data sets simulated: a rule of thumb with no
  # published source (approved 2026-11-30).
  lost <- vapply(done, function(z) z[[3]], TRUE)
  if (any(vapply(J, function(j) sum(!lost[tasks$j == j]) < nr / 2, TRUE)))
    return(list(mde = NA_real_, power = pw, note = sprintf("not available: fewer than half the data sets could be simulated for at least one fold change (%d of %d data sets could not be simulated; the one-half limit is a rule of thumb with no published source)", sum(lost), length(lost))))
  note <- if (length(hit)) sprintf("smallest fold change found with power >= 0.8 on simulated data: %s (log2 %.2f)", MDE_FC[min(hit)], log2(MDE_FC[min(hit)]))
          else sprintf("no fold change up to %s reached power 0.8 on simulated data", max(MDE_FC))
  if (any(lost)) note <- sprintf("%s (%d of %d data sets could not be simulated)", note, sum(lost), length(lost))
  list(mde = if (length(hit)) log2(MDE_FC[min(hit)]) else NA_real_, power = pw, note = note)
}

# The fewest successful fits for a method to be calibrated: R-CALMIN of R-SIMREP, as the same share when a test
# runs fewer simulated data sets.
calib_need <- function(datasets) ceiling(rule("R-CALMIN") * datasets / rule("R-SIMREP"))
successful_fits_text <- function(summary) paste(sprintf("%s %d of %d", summary$method_id, as.integer(summary$datasets - summary$failed_fits), as.integer(summary$datasets)), collapse = "; ")
too_few_fits <- function(summary) if (all(c("datasets", "failed_fits") %in% names(summary))) summary$datasets - summary$failed_fits < calib_need(summary$datasets) else rep(FALSE, nrow(summary))

# The decision (design 5.3 step 4, C13): keep the default if its simulated
# FDR is within R-CAL x R-FDR; otherwise the first method in priority order
# that is; otherwise keep the default with a caveat. A method that failed the
# mock test cannot be chosen, and neither can one with too few successful fits
# (R-CALMIN): it is not calibrated, whatever its false discovery rate.
decide_override <- function(summary, default_id, mock_failed = character(0)) {
  limit <- rule("R-CAL") * rule("R-FDR")
  few <- summary$method_id[too_few_fits(summary)]
  pass <- function(id) { f <- summary$fdr[summary$method_id == id]; length(f) == 1 && is.finite(f) && f <= limit && !id %in% c(mock_failed, few) }
  if (pass(default_id)) return(list(final = default_id, decision = "kept", caveat = ""))
  cat <- catalogue(); pr <- cat[cat$id %in% summary$method_id & nzchar(cat$priority), c("id", "priority")]
  pr <- pr[order(as.integer(pr$priority)), "id"]
  for (id in setdiff(pr, default_id)) if (pass(id)) return(list(final = id, decision = "switched", caveat = ""))
  caveat <- "no method was calibrated on simulated data like yours"
  if (length(few)) caveat <- sprintf("%s (successful fits: %s; at least %s needed, rule R-CALMIN)", caveat, successful_fits_text(summary), paste(unique(calib_need(summary$datasets)), collapse = " or "))
  list(final = default_id, decision = "kept, none calibrated", caveat = caveat)
}

# Step 0, the mock check (C23; CLAUDE.md D19a). Recovery needs a known
# composition in the manifest; the shuffled-label test needs 2 x R-MINGRP mocks.
mock_check <- function(layers, des, manifest_dir, ids) {
  mocks <- des$controls$sample[des$controls$kind == "positive_mock"]
  out <- list(recovery = NULL, test = NULL, failed = character(0), note = NULL)
  if (length(mocks) < 2) { out$note <- sprintf("not run: %d positive_mock sample(s), at least 2 needed", length(mocks)); return(out) }
  rec <- list(); tst <- list()
  for (nm in names(layers)) {
    L <- layers[[nm]]; m <- wide(L, mocks)
    comp <- L$spec$mock_composition
    if (is.null(comp)) rec[[nm]] <- data.frame(layer = nm, sample = rownames(m), known_members = NA, detected = NA, unexpected_read_share = NA, largest_proportion_error = NA,
                                              note = "no mock composition in the manifest (layers: mock_composition), so recovery cannot be measured")
    else {
      kc <- read_table(file.path(manifest_dir, comp)); kc$proportion <- as.numeric(kc$proportion)
      rec[[nm]] <- do.call(rbind, lapply(rownames(m), function(s) {
        x <- m[s, ]; tot <- sum(x); known <- intersect(kc$feature, names(x))
        data.frame(layer = nm, sample = s, known_members = nrow(kc), detected = sum(x[known] > 0),
                   unexpected_read_share = if (tot > 0) sum(x[!names(x) %in% kc$feature]) / tot else NA,
                   # Largest gap between a known member's observed share (among the
                   # known members) and its known proportion; works for any
                   # composition, including equal ones, where a correlation cannot.
                   largest_proportion_error = if (sum(x[known]) > 0) max(abs(x[known] / sum(x[known]) - kc$proportion[match(known, kc$feature)] / sum(kc$proportion))) else NA,
                   note = "")
      }))
    }
    if (length(mocks) < 2 * rule("R-MINGRP")) {
      tst[[nm]] <- data.frame(layer = nm, method_id = NA, calls = NA, result = sprintf("not testable: %d mocks; a shuffled-label test needs at least %d (2 x R-MINGRP)", length(mocks), 2 * rule("R-MINGRP")))
      next
    }
    set.seed(seed_for(60)); half <- sample(rep(c("a", "b"), length.out = length(mocks)))
    g <- factor(half, levels = c("a", "b")); o <- order(g)
    ud <- list(m = round(m[o, , drop = FALSE]), g = g[o], den = NULL, lib = rowSums(m[o, , drop = FALSE]), samples = rownames(m)[o])
    feats <- prevalent(ud$m, ud$g)
    tst[[nm]] <- do.call(rbind, lapply(setdiff(ids, "D01"), function(id) {
      r <- tryCatch(suppressMessages(suppressWarnings(FITS[[id]](ud, feats))), error = caught_message("override mock check", sprintf("%s, %s", nm, id)))
      if (is.character(r)) return(data.frame(layer = nm, method_id = id, calls = NA, result = fit_failed_note(r)))
      ok <- is.finite(r$p); qq <- rep(NA_real_, nrow(r)); qq[ok] <- stats::p.adjust(r$p[ok], "BH")
      k <- sum(!is.na(qq) & qq <= rule("R-FDR"))
      data.frame(layer = nm, method_id = id, calls = k, result = if (k > 0) "fails: reported differences between mock replicates" else "passes")
    }))
  }
  out$recovery <- do.call(rbind, rec); out$test <- do.call(rbind, tst)
  out$failed <- unique(stats::na.omit(out$test$method_id[out$test$result == sprintf("fails: reported differences between mock replicates")]))
  out
}

# Runs steps 0-5 for every Q4 comparison. Returns the per-unit decision, the
# calibration tables and the mock check.
run_override <- function(units, layers, choices, considered, des, bundle_dir, cores = 1L) {
  mk <- mock_check(layers, des, bundle_dir, Q4_CANDIDATES)
  dec <- list(); cal <- list(); reps <- list()
  for (i in seq_along(units)) {
    u <- units[[i]]; L <- layers[[u$layer]]
    if (!u$testable || L$spec$unit != "count") next
    ch <- choices[choices$layer == u$layer & choices$question == "Q4", ]
    # No eligible default (a one-sample group in any predictor does this to the whole layer): nothing to check. Q4 gives the reason.
    if (is.na(ch$final_id)) next
    elig <- considered$id[considered$layer == u$layer & considered$eligible == "yes"]
    ids <- intersect(Q4_CANDIDATES, elig)
    x <- calibrate_unit(u, L, ids, i, cores)
    key <- unit_key(u)
    if (!is.null(x$skipped)) {
      dec[[i]] <- cbind(key, default_id = ch$final_id, final_id = ch$final_id, decision = x$skipped, n_reference = x$n_ref,
                        default_fdr = NA, limit = rule("R-CAL") * rule("R-FDR"), datasets = 0,
                        caveat = if (isTRUE(x$den_bad)) sprintf("not checked on simulated data and not analysed in Q4 (%s)", sub("^not run: ", "", x$skipped))
                                 else sprintf("the default could not be checked on simulated data from your controls (%s); it was kept on the strength of published benchmarks only", sub("^not run: ", "", x$skipped)),
                        mde_log2 = NA_real_, mde_note = sprintf("not available: no simulation (%s)", sub("^not run: ", "", x$skipped)),
                        successful_fits = NA_character_, default_ok_fits = NA_integer_, fits_needed = NA_integer_)
      next
    }
    d <- decide_override(x$summary, ch$final_id, mk$failed)
    cal[[i]] <- cbind(key, n_reference = x$n_ref, x$summary)
    reps[[i]] <- cbind(key, x$per_rep)
    md <- if (d$final %in% names(FITS)) mde_unit(x$sim, d$final, i, cores) else list(mde = NA_real_, note = "not available: no simulation for this method")
    dec[[i]] <- cbind(key, default_id = ch$final_id, final_id = d$final, decision = d$decision, n_reference = x$n_ref,
                      default_fdr = x$summary$fdr[x$summary$method_id == ch$final_id], limit = rule("R-CAL") * rule("R-FDR"),
                      datasets = simrep(), caveat = d$caveat, mde_log2 = md$mde, mde_note = md$note, provisional = SIM_PROVISIONAL,
                      successful_fits = successful_fits_text(x$summary),
                      default_ok_fits = as.integer(sum((x$summary$datasets - x$summary$failed_fits)[x$summary$method_id == ch$final_id])),
                      fits_needed = as.integer(calib_need(simrep())))
  }
  bind <- bind_rows
  list(decisions = bind(dec), calibration = bind(cal), per_rep = bind(reps), mock = mk)
}

# In a longitudinal design the Q4 default is a mixed model (E5), which the
# simulation does not cover: the check is reported as not run, with the
# reason (CLAUDE.md D26). The mock check still runs.
long_override_note <- function(units, layers, choices, des, bundle_dir, considered) {
  mk <- mock_check(layers, des, bundle_dir, Q4_CANDIDATES)
  dec <- do.call(rbind, lapply(Filter(function(u) u$testable, units), function(u) {
    L <- layers[[u$layer]]; final <- if (is.null(L$spec$denominators)) "D09re" else "L02"
    cbind(unit_key(u), default_id = final, final_id = final, decision = "not run: longitudinal design (the simulation check covers the per-timepoint methods; the mixed models are validated at E7)",
          n_reference = length(u$ref_samples), default_fdr = NA, limit = rule("R-CAL") * rule("R-FDR"), datasets = 0, caveat = "",
          mde_log2 = NA_real_, mde_note = "not available: no simulation in a longitudinal design")
  }))
  list(decisions = dec, calibration = NULL, per_rep = NULL, mock = mk)
}
