#!/usr/bin/env Rscript
# One study of the study table through the engine, keeping only outcome, errors, step times and memory.
#   Rscript validation/real_sizes.R <Studies folder> <studies.yaml> <results folder> <study> [cores]
a <- commandArgs(TRUE)
if (length(a) < 4) stop("usage: real_sizes.R <Studies folder> <studies.yaml> <results folder> <study> [cores]")
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "R", "real_bits.R"))
row <- real_run(a[1], a[2], a[3], a[4], if (length(a) > 4) as.integer(a[5]) else 1L)
print(row[, c("study", "outcome", "samples", "features", "seconds", "peak_gb_main_process", "message")], row.names = FALSE)
# A study that did not finish is a result of this run, not a failed task.
