# One bundle, one run, in its own R process (section 15.3). Invented data only.
#   Rscript validation/ve10c/run_one.R <bundle tag> <cores> <output folder> [fresh|shuffle|fresh,shuffle]
# R_LIBS must name the library holding the engine under test. Only the files the mark compares or reports are kept:
# every .csv, run_settings.yaml, step_timings.tsv, engine.yaml.
a <- commandArgs(TRUE); tag <- a[1]; cores <- as.integer(a[2]); out <- a[3]; flags <- if (length(a) > 3) strsplit(a[4], ",")[[1]] else character()
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))))
source(file.path(here, "bundles.R")); library(seqcompendium)
options(seqcompendium.simrep = 6, seqcompendium.chancerep = 3)
if ("shuffle" %in% flags) options(seqcompendium.shuffle_seed = 20261214L)   # arm V-E10c-2: tasks handed out in a shuffled order
b <- file.path(tempdir(), "bundle"); ve10c_bundle(tag, b, if ("fresh" %in% flags) 500000L else 0L)
unlink(out, recursive = TRUE); t0 <- Sys.time()
suppressWarnings(suppressMessages(run_compendium(b, out, cores = cores)))
all <- list.files(out, recursive = TRUE, all.files = TRUE)
keep <- grepl("\\.csv$", all) | basename(all) %in% c("run_settings.yaml", "step_timings.tsv", "engine.yaml")
unlink(file.path(out, all[!keep]))
cat(sprintf("RUN %s cores %d %s %.0f s, %d files kept\n", tag, cores, paste(flags, collapse = ","), as.numeric(difftime(Sys.time(), t0, units = "secs")), sum(keep)))
