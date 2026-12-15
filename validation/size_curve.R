#!/usr/bin/env Rscript
# One size of the sizes table through the engine on an invented bundle, keeping only outcome, errors, step times and settings.
#   Rscript validation/size_curve.R <sizes.yaml> <results folder> <task number> [cores]
#   Rscript validation/size_curve.R <sizes.yaml> list            (prints the size names, one per line = task order)
a <- commandArgs(TRUE)
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "R", "real_bits.R")); source(file.path(here, "R", "size_bits.R"))
if (length(a) == 2 && a[2] == "list") { cat(names(size_table(a[1])), sep = "\n"); quit(status = 0) }
if (length(a) < 3) stop("usage: size_curve.R <sizes.yaml> <results folder> <task number> [cores]")
id <- size_id(a[1], as.integer(a[3]))
row <- size_run(a[1], id, a[2], if (length(a) > 3) as.integer(a[4]) else 1L)
print(row[, c("size", "outcome", "samples", "features", "cores", "seconds", "seconds_1core", "identical_to_one_core", "peak_gb_main_process", "message")], row.names = FALSE)
# A size that did not finish is a result of this run, not a failed task.
