# Four R errors found by the 2026-12-16 malformed-input sweep (engine a495b25, invented toy bundles): each must end in a
# plain stop or a result that says why nothing was tested. Written for the fix. Invented data only.

SW_C <- "layers/toy_counts.tsv"
stop_text <- function(b) { e <- tryCatch({ run_compendium(b, out_dir()); NULL }, seqcompendium_stop = function(e) e); if (is.null(e)) "" else conditionMessage(e) }
no_group <- function(b) edit(b, META, function(x) { x$group <- ""; x })
one_feature <- function(b) {
  edit(b, SW_C, function(x) x[x$feature == x$feature[1], ])
  edit(b, "layers/toy_counts_features.tsv", function(x) x[1, , drop = FALSE])
}

test_that("an empty data file stops the run and says so", {
  expect_match(stop_text(edit(toy("planted_da"), SW_C, function(x) x[0, ])), "has no rows", fixed = TRUE)
})

test_that("a layer in which every sample is zero stops the run and says so", {
  expect_match(stop_text(edit(toy("planted_da"), SW_C, function(x) { x$value <- "0"; x })), "every sample has a total of 0", fixed = TRUE)
})

test_that("a sample total above the limit stops the run and names the sample", {
  b <- edit(toy("planted_da"), SW_C, function(x) { x$value[1] <- "1000000000000"; x })
  msg <- stop_text(b)
  expect_match(msg, "total count of", fixed = TRUE); expect_match(msg, "more than the 1e+09", fixed = TRUE)
})

test_that("a sample total at the limit passes the input check", {
  x <- list(l = list(spec = list(unit = "count"), data = data.frame(sample = "a", feature = c("f", "g"), value = c("999999999", "1")),
                     features = data.frame(feature = c("f", "g"))))
  expect_false(any(grepl("total count", check_layers(x, data.frame(sample = "a"))$stops)))
})

test_that("a predictor with no value in any sample: the run finishes and nothing is tested for it", {
  o <- out_dir(); l <- run_compendium(no_group(toy("planted_da")), o)
  expect_false(any(l$status == "lead" & l$question %in% c("Q4", "Q7")))
  expect_true(file.exists(file.path(o, "report", "compendium_report.md")))
})

test_that("a table with one feature: the run finishes, and the diversity agreement comparison is left out", {
  o <- out_dir(); run_compendium(one_feature(toy("planted_da")), o)
  expect_true(file.exists(file.path(o, "report", "compendium_report.md")))
  f <- file.path(o, "04_agreement", "Q2.csv")
  expect_false(file.exists(f) && any(utils::read.csv(f)$method_id == "A01"))
})
