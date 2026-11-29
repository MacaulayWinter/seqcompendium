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
  one <- function(x) gsub("[[:space:]]+", " ", trimws(paste(x, collapse = " ")))
  if (!is.null(.errors$held)) { .errors$held[[length(.errors$held) + 1]] <- list(place = place, context = one(context), message = message); return(invisible(NULL)) }
  if (is.null(.errors$path)) return(invisible(NULL))
  utils::write.table(data.frame(place = one(place), context = one(context), message = one(message)), .errors$path,
                     append = TRUE, sep = ",", row.names = FALSE, col.names = FALSE, qmethod = "double", fileEncoding = "UTF-8")
  invisible(NULL)
}

# An error handler for tryCatch that keeps the message and returns `value`.
caught <- function(place, context = "", value = NULL) {
  force(value)
  function(e) { note_error(place, context, conditionMessage(e)); value }
}

# The same, for a catch that uses the message as its value, or passes the error on.
caught_message <- function(place, context = "") function(e) { note_error(place, context, conditionMessage(e)); conditionMessage(e) }
caught_error <- function(place, context = "") function(e) { note_error(place, context, conditionMessage(e)); e }

# Tasks that may run in forked workers must not write to the file themselves: their notes are held, returned with
# the task's result and written by the parent in task order, so the file is the same for any number of cores.
errors_hold <- function(expr) {
  old <- .errors$held; .errors$held <- list(); on.exit(.errors$held <- old)
  value <- expr
  list(value = value, notes = .errors$held)
}
errors_replay <- function(notes, prefix = "") for (n in notes) note_error(n$place, paste(c(prefix, n$context)[nzchar(c(prefix, n$context))], collapse = ", "), n$message)
