# warnings.R: what the engine says about a bundle's own warnings and about differential abundance (E1; approved
# 2026-11-29, option A; the form is provisional until the user confirms it).
# The wording and the names live here and nowhere else: a change is an edit of this file.

# Differential abundance is labelled "not validated" until a pre-registered validation passes. The label is removed by
# hand, here (W38).
DA_LABEL <- "differential abundance not validated"
DA_FLAG <- "da_not_validated"
DA_SENTENCE <- sprintf("**Note: %s.** The engine's methods for differential abundance have not passed a pre-registered validation, so read these results as things worth a closer look, not findings.", DA_LABEL)

# PENDING USER (it widens the approved wording; a reviewer's addition): one line on the engine's overall status, at the top
# of every report. To remove it, make status_lines() return NULL.
STATUS_SENTENCE <- "This engine version has no validated release; differential abundance in particular did not pass its check against published results."
status_lines <- function() c(paste0("> ", STATUS_SENTENCE), "")

BUNDLE_WARNINGS_FILE <- "00_input_check/bundle_warnings.csv"
BUNDLE_WARNINGS_FLAG <- "bundle_warnings"
bundle_warnings_short <- function(n) sprintf("the bundle supplied %d warning(s): see the report and %s", n, BUNDLE_WARNINGS_FILE)

# The warnings a bundle's manifest supplies (a list called `warnings`), as a table: number, warning, text. Text is kept as
# written; a value that is not text is shown as given (deparsed) and marked text = FALSE. NULL when there are none.
bundle_warnings <- function(man) {
  w <- man$warnings
  if (is.null(w) || !length(w)) return(NULL)
  if (!is.list(w)) w <- as.list(w)
  is_text <- vapply(w, function(x) is.character(x) && length(x) == 1 && !is.na(x), TRUE)
  data.frame(number = seq_along(w), warning = vapply(seq_along(w), function(i) if (is_text[i]) w[[i]] else paste(deparse(w[[i]]), collapse = " "), ""),
             text = is_text, stringsAsFactors = FALSE)
}

# The input-check note when some warning is not text.
bundle_warnings_note <- function(bw) {
  if (is.null(bw) || all(bw$text)) return(NULL)
  data.frame(check = "bundle warnings", status = "note",
             message = sprintf("warning(s) %s in the manifest are not text; they are shown as given.", paste(bw$number[!bw$text], collapse = ", ")))
}

# Text shown as written, never interpreted: a Markdown code span whose delimiter is longer than any run of backticks inside.
code_span <- function(x) {
  x <- gsub("[[:space:]]+", " ", trimws(x))
  runs <- regmatches(x, gregexpr("`+", x))[[1]]
  d <- strrep("`", max(c(0, nchar(runs))) + 1)
  pad <- if (grepl("^`|`$", x)) " " else ""
  paste0(d, pad, x, pad, d)
}

# The report's block of warnings, once.
bundle_warnings_lines <- function(bw) {
  if (is.null(bw)) return(NULL)
  c(sprintf("**Warnings supplied with the bundle** (%d, as its maker wrote them; also in `%s`):", nrow(bw), BUNDLE_WARNINGS_FILE), "",
    sprintf("%d. %s%s", bw$number, vapply(bw$warning, code_span, ""), ifelse(bw$text, "", " (not text; shown as given)")), "")
}

# The leads: every row of Q4, Q7 and (in a longitudinal design) the per-feature rows of Q6 carry the label, as a flag
# and, where the row was tested, in its caveats (a not-testable row's caveats say why it was not tested). When the
# bundle supplied warnings every row carries the flag and the short caveat.
add_text <- function(old, new) ifelse(is.na(old) | !nzchar(old), new, paste(old, new, sep = "; "))
mark_leads <- function(leads, n_bundle_warnings, longitudinal) {
  da <- leads$question %in% c("Q4", "Q7") | (longitudinal & leads$question == "Q6" & !grepl("^whole community", leads$feature))
  tested <- da & leads$status %in% c("lead", "no_evidence")
  leads$flags[da] <- add_text(leads$flags[da], DA_FLAG)
  leads$caveats[tested] <- add_text(leads$caveats[tested], DA_LABEL)
  if (n_bundle_warnings > 0) {
    leads$flags <- add_text(leads$flags, BUNDLE_WARNINGS_FLAG)
    leads$caveats <- add_text(leads$caveats, bundle_warnings_short(n_bundle_warnings))
  }
  leads
}
