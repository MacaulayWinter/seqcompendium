# DivNet is no longer part of the default Q2 alpha-diversity agreement check (user, 2026-12-09: "Leave marked unused").
# The rule R-DIVNETMAX and the catalogue row A04 stay, marked unused, so DivNet can return after a seed-stability test.
# Written before the code it judges. Invented data only.

test_that("Q2 agreement gives plug-in Hill numbers (A01) only: no DivNet rows, and DivNet is never called", {
  b <- toy("main"); bb <- read_bundle(b); g <- check_guide(bb$md, bb$guide); lc <- check_layers(bb$layers, g$md)
  des <- read_design(g$md, bb$guide, g$info); un <- contrast_units(lc$layers, des, design_cells(des))
  testthat::local_mocked_bindings(load_before_seed = function(...) stop("DivNet's packages were loaded"))
  a <- q2_agreement(un, lc$layers, des)
  expect_setequal(unique(a$method_id), "A01")
  expect_setequal(unique(a$q_order), 0:2)
  expect_false(any(grepl("DivNet", a$note)))
})

test_that("with one alternative, every Q2 label is agreed or disagreed; 'partly agreed' cannot occur", {
  primary <- data.frame(contrast = "B vs A", status = c("lead", "lead", "no_evidence"), effect = c(1, 1, 0.1), stringsAsFactors = FALSE)
  alt <- data.frame(contrast = "B vs A", effect = 1, p = 0.5, call = TRUE, stringsAsFactors = FALSE)
  one <- agreement_labels(primary[1, ], alt, "contrast")
  expect_identical(one$agreement, "1/1"); expect_identical(one$agreement_label, "agreed")
  alt$call <- FALSE
  none <- agreement_labels(primary[1, ], alt, "contrast")
  expect_identical(none$agreement, "0/1"); expect_identical(none$agreement_label, "disagreed")
})

test_that("the catalogue lists A01 as the only Q2 agreement method; A04 stays in the catalogue, marked unused, with its reason", {
  expect_identical(agreement_ids("Q2", list(spec = list(denominators = NULL))), "A01")
  cat <- catalogue(); a4 <- cat[cat$id == "A04", ]
  expect_identical(nrow(a4), 1L)
  expect_identical(a4$role, "excluded")
  expect_match(a4$engine_note, "not used in the default Q2 agreement check since 2026-12-09", fixed = TRUE)
  expect_match(a4$engine_note, "seed-stability test", fixed = TRUE)
  expect_false(is.null(rule("R-DIVNETMAX")))   # kept, unused
})

test_that("the report says plainly that DivNet was removed, why, and what a Q2 'agreed' now rests on", {
  s <- q2_alternatives_sentence()
  expect_match(s, "plug-in Hill numbers on rarefied counts (A01)", fixed = TRUE)
  expect_match(s, "DivNet is no longer part of this check", fixed = TRUE)
  expect_match(s, "rests on this one alternative", fixed = TRUE)
  expect_match(s, "were not reproducible", fixed = TRUE)
  expect_false(grepl("first call", s, fixed = TRUE))
  expect_match(s, "seed-stability test", fixed = TRUE)
  expect_false(grepl("A04, q = 1 and 2 only", s, fixed = TRUE))
})

test_that("the first-call loading before the seed (D53) still happens in a multi-core run", {
  seen <- NULL
  testthat::local_mocked_bindings(load_before_seed = function(pkgs) { seen <<- pkgs; stop("loaded") }, check_cores = function(cores) cores)
  skip_if(.Platform$OS.type == "windows")
  expect_error(par_map(list(1, 2), identity, cores = 2L), "loaded")
  expect_identical(seen, DIVNET_LOADS)
})
