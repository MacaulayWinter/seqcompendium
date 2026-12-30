# The engine fixes approved on 2026-11-29 (item 8 choices 8a to 8e). Written before the code they judge.
# Names are used bare: the installed package's namespace is the test environment.

# ---- 8a: a method with too few successful calibration fits is not calibrated ------------------------------

cal <- function(fdr, ok, n = 100) data.frame(method_id = names(fdr), datasets = n, failed_fits = n - ok[names(fdr)], fdr = unname(fdr))

test_that("8a: the floor is R-CALMIN = 90 of the 100 simulated data sets, and the rules version moved", {
  expect_equal(rule("R-CALMIN"), 90); expect_equal(rule("R-SIMREP"), 100)
  expect_identical(rules()$rules_version, "2026-12-17.2")
  expect_equal(calib_need(100), 90); expect_equal(calib_need(10), 9); expect_equal(calib_need(6), 6)   # the same share under the test hook
})

test_that("8a: 90 successful fits count as calibrated, 89 do not", {
  s <- cal(c(D01 = 0, D09 = 0.05), c(D01 = 90, D09 = 100))
  expect_equal(decide_override(s, "D01")$decision, "kept")
  s <- cal(c(D01 = 0, D09 = 0.05), c(D01 = 89, D09 = 100))
  x <- decide_override(s, "D01"); expect_equal(x$decision, "switched"); expect_equal(x$final, "D09")
})

test_that("8a: one successful fit with no calls no longer passes; the others are tried in priority order", {
  s <- cal(c(D01 = 0, D09 = 0, D06 = 0.10), c(D01 = 1, D09 = 50, D06 = 95))
  x <- decide_override(s, "D01"); expect_equal(x$decision, "switched"); expect_equal(x$final, "D06")
})

test_that("8a: if none qualifies the default is kept, none calibrated, with each method's count of successful fits", {
  s <- cal(c(D01 = 0, D09 = 0.40), c(D01 = 3, D09 = 100))
  x <- decide_override(s, "D01")
  expect_equal(x$decision, "kept, none calibrated"); expect_equal(x$final, "D01")
  expect_match(x$caveat, "no method was calibrated on simulated data like yours", fixed = TRUE)
  expect_match(x$caveat, "D01 3 of 100", fixed = TRUE); expect_match(x$caveat, "D09 100 of 100", fixed = TRUE)
  expect_equal(successful_fits_text(s), "D01 3 of 100; D09 100 of 100")
  # With every method fitted often enough, the caveat is the one it was before.
  y <- decide_override(cal(c(D01 = 0.40, D09 = 0.30), c(D01 = 100, D09 = 100)), "D01")
  expect_equal(y$caveat, "no method was calibrated on simulated data like yours")
})

test_that("8a: the report does not blame the false discovery rate when the default lacked fits", {
  d <- data.frame(contrast = "b vs a", timepoint = "all", block = "all", datasets = 100, n_reference = 12, default_fdr = 0, limit = 0.2,
                  final_id = "D09", decision = "switched", default_ok_fits = 3, fits_needed = 90)
  s <- override_sentence(d)
  expect_match(s, "3 of 100", fixed = TRUE); expect_match(s, "R-CALMIN", fixed = TRUE); expect_no_match(s, "false discovery rate was")
  d$default_ok_fits <- 100; d$default_fdr <- 0.35
  expect_match(override_sentence(d), "the default's false discovery rate was 0.35", fixed = TRUE)
  d$decision <- "kept, none calibrated"; d$default_ok_fits <- 3
  expect_match(override_sentence(d), "3 of 100", fixed = TRUE)
})

# ---- 8b: engine identity and kept error messages ------------------------------------------------------------

test_that("8b (G6): the version moved, and the commit is read from what installation wrote", {
  expect_true(utils::compareVersion(ENGINE_VERSION(), "0.0.0.9006") >= 0 || ENGINE_VERSION() == "host")
  f <- tempfile(); writeLines("0123456789abcdef0123456789abcdef01234567", f)
  expect_equal(engine_commit(f), "0123456789abcdef0123456789abcdef01234567")
  expect_equal(engine_commit(""), "not recorded")
})

errlog <- function() { o <- tempfile("out"); errors_start(o); o }
read_errors <- function(o) utils::read.csv(file.path(o, "provenance", "errors.csv"), stringsAsFactors = FALSE)

test_that("8b (E2): errors.csv is written with its header, takes one row per caught error, and stops taking them after the run", {
  o <- errlog(); on.exit(errors_stop())
  expect_equal(names(read_errors(o)), c("place", "context", "message")); expect_equal(nrow(read_errors(o)), 0)
  v <- tryCatch(stop("cannot allocate vector of size 2 Gb\nsecond line"), error = caught("a place", "a context", value = NA))
  expect_true(is.na(v))
  x <- read_errors(o); expect_equal(x$place, "a place"); expect_equal(x$context, "a context")
  expect_equal(x$message, "cannot allocate vector of size 2 Gb second line")
  errors_stop(); tryCatch(stop("later"), error = caught("b")); expect_equal(nrow(read_errors(o)), 1)
})

test_that("8b (E2): a swallowed fitting error now leaves its message (Welch on CLR with no variation)", {
  o <- errlog(); on.exit(errors_stop())
  # Every sample the same, and not zero after the log-ratio (a mean of exactly zero gives NaN, not an error).
  m <- matrix(rep(c(5, 50), each = 6), 6, 2, dimnames = list(sprintf("s%d", 1:6), c("f1", "f2")))
  r <- fit_welch_clr(list(m = m, g = factor(rep(c("a", "b"), each = 3), levels = c("a", "b"))), "f1")
  expect_true(is.na(r$p))
  x <- read_errors(o); expect_equal(x$place, "Q4 Welch test on CLR"); expect_equal(x$context, "f1"); expect_match(x$message, "constant")
})

test_that("8b (E2): notes made inside a calibration task are held and written afterwards, in task order", {
  o <- errlog(); on.exit(errors_stop())
  task <- function(i) errors_hold({ note_error("inside", i, "boom"); i * 2 })
  got <- lapply(1:3, task)
  expect_equal(nrow(read_errors(o)), 0)                     # nothing written from inside a task
  expect_equal(vapply(got, function(g) g$value, 1), c(2, 4, 6))
  for (i in c(1, 2, 3)) errors_replay(got[[i]]$notes, sprintf("set %d", i))
  x <- read_errors(o); expect_equal(x$context, c("set 1, 1", "set 2, 2", "set 3, 3")); expect_equal(x$message, rep("boom", 3))
  # Holding ends with the task, also when it stops.
  try(errors_hold(stop("x")), silent = TRUE); note_error("after", "", "written"); expect_equal(utils::tail(read_errors(o)$place, 1), "after")
})

test_that("8b (E2): the handler for a message used as a value keeps it too, and an error passed on is kept first", {
  o <- errlog(); on.exit(errors_stop())
  v <- tryCatch(stop("bad reference"), error = caught_message("simulator"))
  expect_identical(v, "bad reference")
  m <- matrix(1, 4, 1, dimnames = list(sprintf("s%d", 1:4), "f1"))
  expect_error(fit_linda(list(m = m, g = factor(c("a", "a", "b", "b")), samples = rownames(m), cov = NULL), "not_a_feature"))
  x <- read_errors(o); expect_equal(x$place, c("simulator", "Q4 LinDA, first attempt")); expect_true(all(nzchar(x$message)))
})

# Every error catch in R/, by function: TRUE keeps its message in errors.csv; FALSE does not, for the reason given.
# A new or moved catch fails this test until it is listed here.
CATCHES <- list(
  "longitudinal.R q2_long"              = c(logged = 2, not = 0),
  "longitudinal.R fit_glmm_nb"          = c(logged = 1, not = 0),
  "longitudinal.R glmm_coefs"           = c(logged = 1, not = 0),
  "longitudinal.R check_glmm"           = c(logged = 1, not = 0),
  "longitudinal.R q4_long"              = c(logged = 2, not = 0),
  "longitudinal.R long_feature_rows"    = c(logged = 1, not = 0),
  "longitudinal.R long_agreement"       = c(logged = 0, not = 1),   # agreement only (GEE)
  "longitudinal.R long_change_rows"     = c(logged = 1, not = 0),
  "longitudinal.R change_agreement_alpha" = c(logged = 0, not = 1), # agreement only (GAMM)
  "loo.R loo_q2_snapshot"               = c(logged = 0, not = 1),   # leave-one-out: changes stability, not a status or a method
  "loo.R loo_q4_refit"                  = c(logged = 0, not = 2),
  "loo.R loo_run"                       = c(logged = 0, not = 2),   # step 2: a refit error is caught and re-raised in task order; a dead worker is reworded
  "loo.R loo_q7"                        = c(logged = 0, not = 1),
  "loo.R long_refit"                    = c(logged = 0, not = 1),
  "override.R calibrate_unit"           = c(logged = 2, not = 0),   # the fits, and the simulator fit (it decides whether a method can be switched)
  "override.R mde_unit"                 = c(logged = 0, not = 1),   # minimum detectable effect
  "override.R simulate_unit"            = c(logged = 1, not = 0),   # the simulator's two calls, and nothing else
  "override.R mock_check"               = c(logged = 1, not = 0),   # a method whose mock test errored stays choosable
  "q2.R q2_alpha"                       = c(logged = 1, not = 0),
  "q4.R fit_linda"                      = c(logged = 2, not = 0),   # a first error leads to a retry that changes the result
  "q4.R fit_welch_clr"                  = c(logged = 1, not = 0),
  "q4.R fit_zinb"                       = c(logged = 1, not = 0),
  "q4.R check_nb"                       = c(logged = 2, not = 0),
  "q4.R q4_unit"                        = c(logged = 3, not = 0),
  "q4.R q4_agreement"                   = c(logged = 0, not = 1),   # message already in the agreement note
  "q4.R describe_lefse"                 = c(logged = 0, not = 1),   # describe-only
  "questions.R q3_composition"          = c(logged = 1, not = 0),
  "questions.R q2_agreement"            = c(logged = 0, not = 1),   # agreement only
  "parallel.R available_ram_gb"         = c(logged = 0, not = 3),   # asking the machine about itself, not a fit
  "parallel.R peak_rss_gb"              = c(logged = 0, not = 1),
  "run.R write_provenance"              = c(logged = 0, not = 1),
  "units.R composition_distance"        = c(logged = 1, not = 0))   # a failing distance is recorded and Q3 says so

test_that("8b (E2): the list of error catches is the one written here", {
  src <- Sys.getenv("SEQCOMPENDIUM_SOURCE", test_path("..", ".."))
  skip_if_not(dir.exists(file.path(src, "R")), "package source not available")
  found <- list()
  walk <- function(e, where) {
    if (is.call(e)) {
      f <- e[[1]]
      if (identical(f, as.name("tryCatch")) || identical(f, as.name("try"))) {
        h <- paste(deparse(as.list(e)[["error"]]), collapse = " ")
        k <- if (grepl("caught(_message|_error)?[(]", h) || grepl("keep_message", h, fixed = TRUE)) "logged" else "not"
        if (is.null(found[[where]])) found[[where]] <<- c(logged = 0, not = 0)
        found[[where]][[k]] <<- found[[where]][[k]] + 1
      }
    }
    if (is.call(e) || is.pairlist(e)) {
      ch <- as.list(e)   # an empty argument, as in x[, 1], is the empty symbol and cannot be passed on
      for (i in seq_along(ch)) if (!(is.symbol(ch[[i]]) && !nzchar(as.character(ch[[i]])))) walk(ch[[i]], where)
    }
  }
  for (file in list.files(file.path(src, "R"), full.names = TRUE)) {
    if (basename(file) == "errors.R") next
    for (top in as.list(parse(file))) {
      name <- if (is.call(top) && identical(top[[1]], as.name("<-"))) paste(deparse(top[[2]]), collapse = "") else "(top level)"
      walk(top, paste(basename(file), name))
    }
  }
  found <- found[sort(names(found))]; want <- CATCHES[sort(names(CATCHES))]
  expect_identical(names(found), names(want))
  for (n in intersect(names(found), names(want))) expect_equal(found[[n]], want[[n]], info = n)
})

# ---- 8c: the screen's warning on Q7 rows -------------------------------------------------------------------

test_that("8c: the Q7 caveat names the number left out; nothing is added where nothing was left out", {
  expect_match(screen_set_caveat(4), "left 4 feature(s) out of this comparison's Q4 tests", fixed = TRUE)
  expect_match(screen_set_caveat(4), "not in the ranking this set test uses", fixed = TRUE)
  r <- data.frame(feature = c("set1", "set2"))
  expect_identical(add_screen_caveat(r, character(0)), r)
  expect_equal(add_screen_caveat(r, c("x", "y"))$caveat, rep(screen_set_caveat(2), 2))
})

# ---- 8d and 8e: Q2 with skewed residuals -----------------------------------------------------------------

# A two-group comparison with hand-chosen Hill numbers (the engine's own Hill calculation is replaced by the argument).
# `values`: named by sample. `run`: a batch column, balanced over the groups, when covariates are wanted.
q2_case <- function(values, covariate = FALSE) {
  s <- names(values); n <- length(s) / 2
  study <- data.frame(sample = s, group = rep(c("a", "b"), each = n), run = rep(c("r1", "r2"), length.out = 2 * n))
  des <- list(study = study, grouping = "group", batch = if (covariate) "run" else character(0), continuous = character(0), subject = NA_character_,
              types = list(group = "categorical", run = "categorical"), levels_of = function(x) if (x == "group") c("a", "b") else character(0))
  cells <- data.frame(sample = s, timepoint = "all", block = "all")
  layers <- list(L = list(spec = list(unit = "count"), data = data.frame(sample = s, feature = "f1", value = 10)))
  hill <- function(m) data.frame(sample = rep(rownames(m), each = 3), q_order = rep(c(0, 1, 2), nrow(m)),
                                 hill = rep(values[rownames(m)], each = 3), coverage = 1, m = 10, method = "invented")
  q2_alpha(layers, des, cells, hill = hill)
}
# Skewed within groups: two large outliers among small spread. Symmetric: evenly spaced.
SKEWED <- stats::setNames(c(10, 10.1, 10.2, 10.3, 10.4, 10.5, 10.6, 10.7, 10.8, 30,   12, 12.1, 12.2, 12.3, 12.4, 12.5, 12.6, 12.7, 12.8, 32), sprintf("s%02d", 1:20))
EVEN <- stats::setNames(c(seq(10, 19), seq(13, 22)), sprintf("s%02d", 1:20))
skew <- function(r) mean(r^3) / stats::sd(r)^3

test_that("8d: without covariates a skewed comparison moves to Wilcoxon, labelled as not adjusted, with the mean difference and the caveat", {
  x <- q2_case(SKEWED)$results
  expect_true(all(x$method_id == "K02" & x$method_role == "fallback rung 1"))
  expect_true(all(startsWith(x$adjusted_for, "not adjusted (rank test); adjusted for nothing")))
  expect_equal(x$effect, rep(mean(SKEWED[11:20]) - mean(SKEWED[1:10]), 3))
  expect_equal(x$p, rep(suppressWarnings(stats::wilcox.test(SKEWED[11:20], SKEWED[1:10])$p.value), 3))
  expect_true(all(is.na(x$ci_low) & is.na(x$ci_high)))
  expect_true(all(grepl("the Welch test was replaced by the Wilcoxon rank-sum test", x$caveat)))
})

test_that("8d, 8e: a symmetric comparison is untouched, with and without a covariate", {
  a <- q2_case(EVEN)$results; expect_true(all(a$method_id == "A02" & a$method_role == "default" & a$caveat == ""))
  b <- q2_case(EVEN, TRUE)$results; expect_true(all(b$method_id == "A02lm" & b$method_role == "default" & b$caveat == ""))
  expect_false(any(grepl("rank test", c(a$adjusted_for, b$adjusted_for))))
})

test_that("8e: with a covariate a skewed comparison keeps the adjusted model, says the check failed, and cannot be tier 1", {
  out <- q2_case(SKEWED, TRUE); x <- out$results
  d <- data.frame(h = SKEWED, run = factor(rep(c("r1", "r2"), 10)), g = factor(rep(c("a", "b"), each = 10)))
  fit <- stats::lm(h ~ run + g, d); co <- summary(fit)$coefficients["gb", ]; sk <- skew(stats::residuals(fit))
  expect_gt(abs(sk), 1)
  expect_true(all(x$method_id == "A02lm"))
  expect_true(all(x$method_role == "default, check failed (skewed residuals)"))
  expect_equal(x$effect, rep(co[[1]], 3)); expect_equal(x$p, rep(co[[4]], 3)); expect_true(all(is.finite(x$ci_low) & is.finite(x$ci_high)))
  expect_true(all(grepl("^adjusted for run", x$adjusted_for)))
  expect_equal(unique(x$caveat), sprintf("residual skewness %.2f exceeds R-SKEW (%s); the linear model and its adjustment were kept although this check failed, so read its p-value and interval with caution", sk, rule("R-SKEW")))
  expect_true(all(x$status %in% c("lead", "no_evidence")))
  expect_true(all(out$diagnostics$failed & out$diagnostics$action == "kept the adjusted linear model, with a caveat"))
  expect_equal(out$diagnostics$residual_skewness, rep(sk, 3))
  expect_equal(tier_of("lead", "agreed", "yes", x$method_role[1], "", x$effect[1], NA_real_), 2L)
})

test_that("8d (c): the skewness comes from the fitted model's residuals, not the group means", {
  # A covariate with a large effect: the raw values are skewed within groups, the model's residuals are not.
  v <- EVEN; v[c(1, 11)] <- v[c(1, 11)] + 100
  s <- names(v); study_run <- ifelse(s %in% s[c(1, 11)], "r2", "r1")
  x <- local({
    study <- data.frame(sample = s, group = rep(c("a", "b"), each = 10), run = study_run)
    des <- list(study = study, grouping = "group", batch = "run", continuous = character(0), subject = NA_character_,
                types = list(group = "categorical", run = "categorical"), levels_of = function(z) if (z == "group") c("a", "b") else character(0))
    q2_alpha(list(L = list(spec = list(unit = "count"), data = data.frame(sample = s, feature = "f1", value = 10))), des,
             data.frame(sample = s, timepoint = "all", block = "all"),
             hill = function(m) data.frame(sample = rep(rownames(m), each = 3), q_order = rep(c(0, 1, 2), nrow(m)), hill = rep(v[rownames(m)], each = 3), coverage = 1, m = 10, method = "invented"))
  })
  expect_gt(abs(skew(c(v[1:10] - mean(v[1:10]), v[11:20] - mean(v[11:20])))), 1)
  expect_true(all(abs(x$diagnostics$residual_skewness) <= 1))
  expect_true(all(x$results$method_id == "A02lm" & x$results$method_role == "default"))
})

test_that("8e: the report counts the comparisons moved and those kept with the caveat separately", {
  x <- data.frame(method_id = c("K02", "A02lm", "A02lm", "A02", "A02lm"),
                  method_role = c("fallback rung 1", "default, check failed (skewed residuals)", "default, check failed (skewed residuals)", "default", "default"))
  s <- q2_check_sentence(x)
  expect_match(s, "1 of 5 comparisons moved", fixed = TRUE); expect_match(s, "2 kept the adjusted linear model with a caveat", fixed = TRUE)
})
