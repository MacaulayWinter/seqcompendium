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
  expect_match(stop_text(edit(toy("planted_da"), SW_C, function(x) { x$value <- "0"; x })), "no study sample has any counts", fixed = TRUE)
})

test_that("a sample total above the limit stops the run and names the sample", {
  b <- edit(toy("planted_da"), SW_C, function(x) { x$value[1] <- "1000000000000"; x })
  msg <- stop_text(b)
  expect_match(msg, "total count of", fixed = TRUE); expect_match(msg, "more than the 1,000,000,000", fixed = TRUE)
})

test_that("a sample total at the limit passes the input check", {
  x <- list(l = list(spec = list(unit = "count"), data = data.frame(sample = "a", feature = c("f", "g"), value = c("999999999", "1")),
                     features = data.frame(feature = c("f", "g"))))
  old <- options(seqcompendium.ram_gb = 100); on.exit(options(old))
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
  expect_true(all(is.na(utils::read.csv(f)$p)))
})

# ---- reviewer changes on 0eda79b --------------------------------------------

only_group <- function(b, value) edit(b, META, function(x) { x$group[x$group != ""] <- value; x })
reasons <- function(l, q, text) l$caveats[l$question == q & l$status == "not_testable" & grepl(text, l$caveats, fixed = TRUE)]

test_that("no values or one group: every per-group question has a row saying why", {
  for (v in list(list(b = no_group(toy("planted_da")), text = "has no value for any sample here"),
                 list(b = only_group(toy("planted_da"), "control"), text = "has only one group here"))) {
    l <- run_compendium(v$b, out_dir())
    for (q in c("Q2", "Q3", "Q4", "Q5", "Q7")) expect_gt(length(reasons(l, q, v$text)), 0, label = paste(q, v$text))
    expect_false(any(duplicated(l$lead_id)))
  }
})

test_that("longitudinal design with an empty group column: the per-timepoint rows say why", {
  l <- run_compendium(no_group(toy("long_planted")), out_dir())
  for (q in c("Q2", "Q3", "Q4", "Q5", "Q7")) expect_gt(length(reasons(l, q, "has no value")), 0, label = q)
  expect_true(any(l$question == "Q6" & l$status == "not_testable"))
})

test_that("study samples all zero stops; counts in control samples do not rescue it", {
  md <- data.frame(sample = c("s1", "s2", "neg"), kind = c("none", "none", "negative_extraction"))
  layer <- function(v) list(l = list(spec = list(unit = "count"), features = data.frame(feature = "f"),
                                     data = data.frame(sample = md$sample, feature = "f", value = v)))
  has <- function(v) any(grepl("no study sample has any counts", check_layers(layer(v), md, c("s1", "s2"))$stops, fixed = TRUE))
  expect_true(has(c("0", "0", "0")))
  expect_true(has(c("0", "0", "7")))
  expect_false(has(c("0", "5", "0")))
})

test_that("the limit message is in plain digits", {
  msg <- stop_text(edit(toy("planted_da"), SW_C, function(x) { x$value[1] <- "3000000000"; x }))
  expect_match(msg, "1,000,000,000", fixed = TRUE); expect_false(grepl("e+", msg, fixed = TRUE))
})

test_that("one feature: the Q2 results say the agreement comparison was not run", {
  o <- out_dir(); run_compendium(one_feature(toy("planted_da")), o)
  r <- utils::read.csv(file.path(o, "03_results", "Q2_alpha", "results.csv"))
  expect_true(all(grepl("only one feature", r$caveat)))
})

# ---- user decisions of 2026-12-17: the memory stop and the denominator warning -------------------------------------

mem_layer <- function(total) list(l = list(spec = list(unit = "count"), features = data.frame(feature = c("f", "g")),
  data = data.frame(sample = "a", feature = c("f", "g"), value = c(as.character(total - 1), "1"))))

test_that("the memory estimate follows the measured curve", {
  expect_equal(q2_memory_gb(1e9), 7.8, tolerance = 0.05); expect_gt(q2_memory_gb(1e8), 0.86); expect_gt(q2_memory_gb(3e8), 2.4)
  expect_lt(q2_memory_gb(3e8), 3.2)
})

test_that("a sample that needs more memory than is available stops the run, naming sample, total, need and have", {
  old <- options(seqcompendium.ram_gb = 2); on.exit(options(old))
  st <- check_layers(mem_layer(5e8), data.frame(sample = "a"))$stops
  expect_length(st, 1); expect_match(st, "sample a has a total count of 500,000,000", fixed = TRUE)
  expect_match(st, "need about 4.0 GB", fixed = TRUE); expect_match(st, "only 2.0 GB is available", fixed = TRUE)
  options(seqcompendium.ram_gb = 100); expect_length(check_layers(mem_layer(5e8), data.frame(sample = "a"))$stops, 0)
})

test_that("a control sample's total does not count towards the memory stop", {
  old <- options(seqcompendium.ram_gb = 2); on.exit(options(old))
  x <- mem_layer(5e8); x$l$data <- rbind(x$l$data, data.frame(sample = "neg", feature = c("f", "g"), value = c("1", "1")))
  expect_length(check_layers(x, data.frame(sample = c("a", "neg")), study = "neg")$stops, 0)
})

test_that("memory that cannot be read: a warning, and the run goes on", {
  old <- options(seqcompendium.ram_gb = NA); on.exit(options(old))
  r <- check_layers(mem_layer(5e8), data.frame(sample = "a"))
  expect_length(r$stops, 0); expect_equal(r$notes$status, "warning"); expect_match(r$notes$message, "could not be read", fixed = TRUE)
})

den_check <- function(b) { o <- out_dir(); run_compendium(b, o); utils::read.csv(file.path(o, "00_input_check", "bundle_check.csv")) }
DN_F <- "layers/toy_counts_denominators.tsv"

test_that("a denominator far from its read total: a warning that names the sample and the cause, nothing refused", {
  b <- edit(toy("planted_da"), DN_F, function(x) { x$total_reads[1] <- "100000000"; x })
  ck <- den_check(b); w <- ck[ck$status == "warning" & grepl("denominator", ck$check), ]
  expect_equal(nrow(w), 1); expect_match(w$message, "may be one extreme denominator", fixed = TRUE); expect_match(w$message, "more than 100 times", fixed = TRUE)
})

test_that("ordinary denominators give no warning, nor does a moderate difference", {
  expect_false(any(grepl("denominator", den_check(toy("planted_da"))$check)))
  b <- edit(toy("planted_da"), DN_F, function(x) { x$total_reads[1] <- as.character(round(as.numeric(x$total_reads[1]) * 20)); x })
  expect_false(any(grepl("denominator", den_check(b)$check)))
})
