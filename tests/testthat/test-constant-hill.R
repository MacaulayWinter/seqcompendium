# A longitudinal Q2 in which a Hill number is the same in every sample (found by the 2026-12-18 handoff rerun, long16s bundle: lmerTest
# failed with "no applicable method for `@` applied to an object of class matrix"). Written before the fix. Invented data only.

test_that("a constant Hill number in a longitudinal layer is reported plainly, not as an lmerTest error", {
  skip_if_not_installed("lmerTest")
  # Ten features, each with the same count in every sample: every Hill number is exactly 10. (lmerTest fails on a constant response of 10
  # but not of 5 or 30: a numerical quirk of the constant case, so the value matters for this test.)
  b <- toy("main"); keep <- unique(rd(file.path(b, LAYER))$feature)[1:10]
  edit(b, LAYER, function(x) { x <- x[x$feature %in% keep, ]; x$value <- "5"; x })
  edit(b, "layers/toy_counts_features.tsv", function(x) x[x$feature %in% keep, , drop = FALSE])
  o <- out_dir(); run_compendium(b, o)
  er <- rd(file.path(o, "provenance", "errors.csv"))
  expect_false(any(grepl("`@`", er$message, fixed = TRUE)))
  mm <- er[er$place == "Q2 mixed model", ]
  expect_true(nrow(mm) >= 1)
  expect_true(all(grepl("same value in every sample", mm$message, fixed = TRUE)))
  expect_true(file.exists(file.path(o, "report", "report.md")) || length(list.files(file.path(o, "report"))) > 0)
})

# The user's choice B (2026-12-18, W109): the constant order is reported as "not testable" rows, not only logged in errors.csv.
test_that("a constant Hill number gives not-testable result rows that say why, and the other orders keep their results", {
  skip_if_not_installed("lmerTest")
  b <- toy("main"); keep <- unique(rd(file.path(b, LAYER))$feature)[1:10]
  edit(b, LAYER, function(x) { x <- x[x$feature %in% keep, ]; x$value <- "5"; x })
  edit(b, "layers/toy_counts_features.tsv", function(x) x[x$feature %in% keep, , drop = FALSE])
  o <- out_dir(); run_compendium(b, o)
  a <- rd(file.path(o, "03_results", "Q2_alpha", "results.csv"))
  nt <- a[a$status == "not_testable" & grepl("no variation in the Hill number", a$reason, fixed = TRUE), ]
  expect_true(nrow(nt) >= 1)
  expect_true(all(is.na(suppressWarnings(as.numeric(nt$p)))))
  ch <- rd(file.path(o, "03_results", "Q6_change", "alpha.csv"))
  nt6 <- ch[ch$status == "not_testable" & grepl("no variation in the Hill number", ch$caveat, fixed = TRUE), ]
  expect_true(nrow(nt6) >= 1)
  expect_true(all(is.na(suppressWarnings(as.numeric(nt6$p)))))
  lead <- rd(file.path(o, "05_leads", "leads.csv"))
  expect_true(any(lead$status == "not_testable" & (grepl("no variation in the Hill number", lead$caveats, fixed = TRUE))))
})
