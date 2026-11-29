# errors.R: messages of errors the engine catches and carries on from (approved 2026-11-29).
#
# Where a caught error around a fit or check can change a lead's status or the method used, its message is kept
# in provenance/errors.csv (place, context, message), written the moment it is caught, so a run that stops still
# has them. Outside a run nothing is written. Never draws a random number, never changes a result.
.errors <- new.env(parent = emptyenv())

errors_start <- function(out) {
  p <- file.path(out, "provenance"); dir.create(p, recursive = TRUE, showWarnings = FALSE)
  .errors$path <- file.path(p, "errors.csv")
  writeLines("\"place\",\"context\",\"message\"", .errors$path)
  invisible(.errors$path)
}
errors_stop <- function() { .errors$path <- NULL; invisible(NULL) }

note_error <- function(place, context = "", message = "") {
  if (is.null(.errors$path)) return(invisible(NULL))
  one <- function(x) gsub("[[:space:]]+", " ", trimws(paste(x, collapse = " ")))
  utils::write.table(data.frame(place = one(place), context = one(context), message = one(message)), .errors$path,
                     append = TRUE, sep = ",", row.names = FALSE, col.names = FALSE, qmethod = "double", fileEncoding = "UTF-8")
  invisible(NULL)
}

# An error handler for tryCatch that keeps the message and returns `value`.
caught <- function(place, context = "", value = NULL) {
  force(value)
  function(e) { note_error(place, context, conditionMessage(e)); value }
}
