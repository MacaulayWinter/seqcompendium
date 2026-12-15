# Reads the runs of mark V-E10c and prints the arms, the coverage and the timings (section 15.3).
#   Rscript validation/ve10c/report.R <results folder>
# Layout: <results>/<bundle>/<run>/ with run one of base_c1 (the step 1 merge commit), new_c1, new_c2, new_c4, new_c4s (shuffled), new_c4b (second run at 4).
root <- commandArgs(TRUE)[1]; here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "bundles.R"))
md5s <- function(d) { f <- sort(list.files(d, pattern = "\\.csv$", recursive = TRUE)); stats::setNames(unname(tools::md5sum(file.path(d, f))), f) }
same <- function(a, b) if (!dir.exists(a) || !dir.exists(b)) NA else identical(md5s(a), md5s(b))
word <- function(x) if (is.na(x)) "not run" else if (x) "identical" else "DIFFERENT"
cat("== Arms (byte-identical .csv files)\n")
arms <- do.call(rbind, lapply(VE10C_BUNDLES, function(b) { r <- function(n) file.path(root, b, n)
  data.frame(bundle = b, A0_base_vs_new_c1 = word(same(r("base_c1"), r("new_c1"))), A1_c1_vs_c2 = word(same(r("new_c1"), r("new_c2"))), A1_c1_vs_c4 = word(same(r("new_c1"), r("new_c4"))),
             A2_c1_vs_shuffled_c4 = word(same(r("new_c1"), r("new_c4s"))), A3_c4_vs_c4_again = word(same(r("new_c4"), r("new_c4b")))) }))
print(arms, row.names = FALSE)
stage_of <- c("Q2_alpha/results" = "snapshot Q2 (serial)", "Q3_composition/results" = "leave-one-out Q3", "Q4_differential/results" = "Q4", "Q5_presence/results" = "snapshot Q5 (serial)",
              "Q7_sets/results" = "snapshot Q7 (serial)", "Q6_change/alpha" = "leave-one-out Q6 diversity", "Q6_change/features" = "leave-one-out Q6 features", "Q6_change/composition" = "leave-one-out Q6 composition")
settings <- function(b, run) { f <- file.path(root, b, run, "provenance", "run_settings.yaml"); if (file.exists(f)) yaml::read_yaml(f)$workers_used else NULL }
cat("\n== Refitted leads per stage and method (new_c1), and the workers each stage reached (new_c2, new_c4, new_c4s, new_c4b)\n")
rows <- list()
for (b in VE10C_BUNDLES) for (f in names(stage_of)) {
  p <- file.path(root, b, "new_c1", "03_results", paste0(f, ".csv")); if (!file.exists(p)) next
  x <- utils::read.csv(p); if (!"loo_stable" %in% names(x)) next; x <- x[which(x$status == "lead" & !grepl("^not run", x$loo_stable)), , drop = FALSE]; if (!nrow(x)) next
  m <- if (!is.null(x$method_id)) x$method_id else x$primary
  for (id in unique(m)) rows[[length(rows) + 1]] <- data.frame(bundle = b, file = f, method = id, refitted_leads = sum(m == id))
}
leads <- do.call(rbind, rows); print(leads, row.names = FALSE)
cat("\n== Workers used per stage label and run (the highest is named; identity is not claimed above it)\n")
w <- do.call(rbind, lapply(VE10C_BUNDLES, function(b) do.call(rbind, lapply(c("new_c2", "new_c4", "new_c4s", "new_c4b"), function(run) { s <- settings(b, run); if (is.null(s)) return(NULL)
  do.call(rbind, lapply(names(s), function(l) data.frame(bundle = b, run = run, stage = l, workers = s[[l]]$workers_used, detail = sub("^.*; ", "", s[[l]]$reason)))) }))))
print(w[grepl("leave-one-out|loop", w$stage), ], row.names = FALSE)
cat("\n== Seconds per leave-one-out step (reported, not pass/fail)\n")
tm <- do.call(rbind, lapply(VE10C_BUNDLES, function(b) do.call(rbind, lapply(c("new_c1", "new_c2", "new_c4"), function(run) { f <- file.path(root, b, run, "provenance", "step_timings.tsv"); if (!file.exists(f)) return(NULL)
  x <- utils::read.delim(f); x <- x[grepl("^leave-one-out", x$step), c("step", "seconds")]; if (nrow(x)) cbind(bundle = b, run = run, x) }))))
if (!is.null(tm)) print(stats::reshape(tm, idvar = c("bundle", "step"), timevar = "run", direction = "wide"), row.names = FALSE)
