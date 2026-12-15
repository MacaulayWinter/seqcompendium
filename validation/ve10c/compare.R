# Compares the .csv files of two runs: same file set, same md5 for each (section 15.3). Exit status 1 if not identical.
#   Rscript validation/ve10c/compare.R <folder A> <folder B>
a <- commandArgs(TRUE)
lf <- function(d) sort(list.files(d, pattern = "\\.csv$", recursive = TRUE))
fa <- lf(a[1]); fb <- lf(a[2]); bad <- character()
if (!identical(fa, fb)) bad <- c(bad, paste("file sets differ:", paste(setdiff(union(fa, fb), intersect(fa, fb)), collapse = ", ")))
common <- intersect(fa, fb)
for (f in common) if (!identical(unname(tools::md5sum(file.path(a[1], f))), unname(tools::md5sum(file.path(a[2], f))))) bad <- c(bad, paste("differs:", f))
if (length(bad)) { cat("DIFFERENT", length(common), "files compared;", paste(bad, collapse = "; "), "\n"); quit(status = 1) }
cat("IDENTICAL", length(common), "files\n")
