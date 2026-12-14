# Long studies: leave-one-out on Q6 composition computes only the PERMANOVA it keeps, and the long steps are timed.
# Written before the change. Invented data only. Names are used bare: the installed package's namespace is the test environment.

# The loop as it was, kept as the reference: every group and change is computed for each left-out sample, then one row kept.
old_loo_q6_composition <- function(r, lus, layers) {
  r$loo_stable <- "not needed (not a lead)"
  worst <- family_worst(r, c("layer", "predictor", "group", "block"))
  for (i in which(r$status == "lead")) {
    x <- r[i, ]; lu <- find_lu(lus, x); if (is.null(lu)) next
    t <- sub(" vs .*$", "", x$change)
    rows <- do.call(rbind, lapply(lu$samples[lu$g == x$group & lu$time %in% c(levels(lu$time)[1], t)], function(s) {
      q <- q6_composition(list(lu_minus(lu, s)), layers)
      q <- if (is.null(q)) NULL else q[q$group == x$group & q$change == x$change, ]
      data.frame(sample = s, effect = if (is.null(q) || !nrow(q)) NA else q$effect, p = if (is.null(q) || !nrow(q)) NA else q$p)
    }))
    r$loo_stable[i] <- loo_verdict(x$effect, x$p, worst[i], rows)
  }
  r
}

long_input <- function(variant) {
  b <- toy(variant); bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md); des <- read_design(g$md, bb$guide, g$info)
  list(lus = long_units(lc$layers, des, design_cells(des)), layers = lc$layers)
}

for (variant in c("long_planted", "long4tp")) {
  test_that(sprintf("Q6 composition leave-one-out gives the old loop's results, byte for byte (%s)", variant), {
    x <- long_input(variant)
    r <- q6_composition(x$lus, x$layers)
    expect_gt(nrow(r), 1)
    r$status <- "lead"   # every row is refitted, whatever the toy data say
    old <- old_loo_q6_composition(r, x$lus, x$layers); new <- loo_q6_composition(r, x$lus, x$layers)
    expect_identical(new, old)
    expect_identical(serialize(new, NULL), serialize(old, NULL))
  })

  test_that(sprintf("asking for one group and change gives that row's numbers from the full run (%s)", variant), {
    x <- long_input(variant); lu <- x$lus[[1]]; s <- lu$samples[1]
    full <- q6_composition(list(lu_minus(lu, s)), x$layers)
    for (i in seq_len(nrow(full))) {
      one <- q6_composition(list(lu_minus(lu, s)), x$layers, only = list(group = full$group[i], change = full$change[i]))
      expect_equal(nrow(one), 1)
      expect_identical(c(one$effect, one$p), c(full$effect[i], full$p[i]))
    }
  })
}

test_that("Q6 composition leave-one-out runs one PERMANOVA per left-out sample", {
  x <- long_input("long4tp"); r <- q6_composition(x$lus, x$layers); r$status <- "no_evidence"; r$status[1] <- "lead"
  real <- vegan::adonis2; n <- 0
  # The call is re-issued from the caller's frame: adonis2 looks up the left-hand side of its formula there.
  testthat::local_mocked_bindings(adonis2 = function(...) { n <<- n + 1; cl <- match.call(); cl[[1]] <- as.name(".real"); eval(cl, list2env(list(.real = real), parent = parent.frame())) }, .package = "vegan")
  loo_q6_composition(r, x$lus, x$layers)
  lu <- x$lus[[1]]; times <- c(levels(lu$time)[1], sub(" vs .*$", "", r$change[1]))
  expect_equal(n, sum(lu$g == r$group[1] & lu$time %in% times))
})

test_that("a longitudinal run records a timing line for each long step", {
  skip_if_not_installed("MIDASim"); skip_if_not_installed("limma"); skip_if_not_installed("iNEXT"); skip_if_not_installed("lmerTest")
  o <- out_dir()
  suppressWarnings(suppressMessages(run_compendium(toy("long_planted"), o)))
  t <- utils::read.delim(file.path(o, "provenance", "step_timings.tsv"))
  expect_true(all(c("Q2 mixed models over time", "Q4 mixed models over time", "Q6 composition over time", "Q6 agreement on diversity changes",
                    "Q6 agreement on feature changes", "leave-one-out Q6 diversity", "leave-one-out Q6 features", "leave-one-out Q6 composition") %in% t$step))
})
