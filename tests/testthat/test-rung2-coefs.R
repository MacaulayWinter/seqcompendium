# Rung 2 of the longitudinal Q4/Q6 fallback (approved 2026-12-04, "Yes, fix after E2"): when a feature drops to rung 2
# because one of its two zero-inflated fits is refused, neither mixed model's estimates are used. Before the fix the
# surviving fit's estimate was shown (as R02mm, "fallback rung 1") beside a caveat saying rung 2. Whether a fit is
# refused depends on the machine, so the refusal is forced here. Written before the code it judges. Invented data only.

SO_RUNG2 <- "so rung 2"
TARGET <- "toyG03"   # both of its zero-inflated fits succeed on the Mac

rung2_input <- function() {
  bb <- read_bundle(toy("main")); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(lus = long_units(lc$layers, des, design_cells(des)), layers = lc$layers, des = des)
}

# Runs q4_long with the target feature's default group-contrast fit refused (so it moves to rung 1) and, at rung 1, the
# zero-inflated fit(s) named in `refuse` refused: "A" = group contrasts, "B" = change contrasts, "none" = neither.
run_refusing <- function(refuse) {
  x <- rung2_input(); lu <- x$lus[[1]]; target <- round(wide(x$layers[[lu$layer]], lu$samples)[lu$samples, TARGET])
  real <- fit_glmm_nb
  testthat::local_mocked_bindings(long_agreement = function(...) NULL, describe_lefse = function(...) data.frame(feature = "none"),
    fit_glmm_nb = function(dat, form, zi = FALSE) {
      if (identical(as.numeric(dat$y), as.numeric(target))) {
        which_fit <- if (grepl("time:g", paste(deparse(form), collapse = " "), fixed = TRUE)) "A" else "B"
        if ((!zi && which_fit == "A") || (zi && which_fit == refuse)) return(NULL)
      }
      real(dat, form, zi)
    })
  o <- tempfile("out"); errors_start(o); on.exit(errors_stop(), add = TRUE)   # add: the mocks are undone by an earlier on.exit
  suppressMessages(suppressWarnings(q4_long(x$lus, x$layers, x$des, NULL)))
}
of_target <- function(d) d[d$feature == TARGET, ]

# On every row, whatever the feature: the rung, the method, its role and the caveat must tell the same story.
expect_rows_agree <- function(q) {
  r <- q$results; cg <- q$change
  said <- grepl(SO_RUNG2, r$caveat, fixed = TRUE)
  expect_identical(said, r$method_role == "fallback rung 2")
  expect_identical(said, r$method_id == "K04"); expect_true(all(r$rung[said] == 2)); expect_false(any(r$rung[!said] == 2))
  said <- grepl(SO_RUNG2, cg$caveat, fixed = TRUE)
  expect_identical(said, cg$method_role == "fallback rung 2"); expect_identical(said, cg$method_id == "K04p")
}

for (refuse in c("B", "A")) local({
  refuse <- refuse
  test_that(sprintf("zero-inflated fit %s refused: both the Q4 rows and the Q6 change rows use the rung 2 tests", refuse), {
    q <- run_refusing(refuse); r <- of_target(q$results); cg <- of_target(q$change)
    expect_gt(nrow(r), 0); expect_gt(nrow(cg), 0)
    expect_true(all(r$rung == 2 & r$method_id == "K04" & r$method_role == "fallback rung 2"))
    expect_true(all(r$effect_unit == "difference in mean CLR" & r$adjusted_for == "not adjusted (per-timepoint test on CLR)"))
    expect_true(all(is.na(r$se)))
    expect_true(all(cg$method_id == "K04p" & cg$method_role == "fallback rung 2" & cg$effect_unit == "mean paired change in CLR"))
    expect_true(all(cg$adjusted_for == "not adjusted (paired test)"))
    expect_true(all(grepl(SO_RUNG2, c(r$caveat, cg$caveat), fixed = TRUE)))
    expect_rows_agree(q)
  })
})

test_that("neither zero-inflated fit refused: the feature stays at rung 1 with the mixed model's estimates", {
  q <- run_refusing("none"); r <- of_target(q$results); cg <- of_target(q$change)
  expect_true(all(r$rung == 1 & r$method_id == "R02mm" & r$method_role == "fallback rung 1"))
  expect_true(all(cg$method_id == "R02mm" & cg$method_role == "fallback rung 1"))
  expect_false(any(grepl(SO_RUNG2, c(r$caveat, cg$caveat), fixed = TRUE)))
})
