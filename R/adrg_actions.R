#' What is left to do in an ADRG, as actions
#'
#' Turns the completion status of an ADRG ([adrg_status()]) into the actions
#' that close its open items, so that they can be shared out and worked
#' through. Each open item becomes one action of one of five kinds:
#'
#' * `Connect`: point `adrg.yml` at a study file that is not set.
#' * `Check`: look at what was read from the files, which could not be read or
#'   is incomplete.
#' * `Confirm`: accept or change a suggested answer, or resolve a value marked
#'   "To confirm".
#' * `Fill in`: give a fact that no file records, under an entry of
#'   `adrg.yml`.
#' * `Write`: write the narrative of a section in `adrg.qmd`.
#'
#' Printing the result gives the actions as a checklist, grouped by kind, to
#' paste into an email, a ticket or meeting notes. [adrg_app()] shows the same
#' list as its home screen.
#'
#' @inheritParams adrg_status
#'
#' @return A data frame of class `adrg_actions`, one row per open item, with
#'   the columns `kind` (a factor with the five kinds above, in that order),
#'   `section`, `title`, `detail`, `status` (`To do` or `To confirm`),
#'   `setting` (the entry of `adrg.yml` that closes it, or `NA`), `question`
#'   (the `id` of a checked question, or `NA`) and `line` (for `Write`, the
#'   line of the section's heading in `qmd`, or `NA`).
#' @export
#' @examples
#' study <- file.path(tempdir(), "study")
#' use_adrg_template(study, overwrite = TRUE)
#' actions <- adrg_actions(file.path(study, "adrg.qmd"))
#' table(actions$kind)
#' head(actions[actions$kind == "Write", c("section", "title")])
adrg_actions <- function(qmd = "adrg.qmd", config = file.path(dirname(qmd), "adrg.yml")) {
  status <- adrg_status(qmd, config)
  actions_of(status, readLines(qmd, encoding = "UTF-8", warn = FALSE))
}

action_kinds <- function() c("Connect", "Check", "Confirm", "Fill in", "Write")

actions_of <- function(status, lines) {
  open <- as.data.frame(status)[status$Status != "Done", , drop = FALSE]
  rows <- lapply(seq_len(nrow(open)), function(i) action_of(open[i, ], lines))
  actions <- data.frame(
    kind = factor(vapply(rows, `[[`, "", "kind"), levels = action_kinds()),
    section = section_number(open$Section),
    title = vapply(rows, `[[`, "", "title"),
    detail = open$Detail,
    status = open$Status,
    setting = vapply(rows, function(r) r$setting %||% NA_character_, ""),
    question = vapply(rows, function(r) r$question %||% NA_character_, ""),
    line = vapply(rows, function(r) r$line %||% NA_integer_, 1L),
    stringsAsFactors = FALSE
  )
  actions <- actions[order(actions$kind, seq_len(nrow(actions))), , drop = FALSE]
  rownames(actions) <- NULL
  class(actions) <- c("adrg_actions", "data.frame")
  actions
}

# The action that closes one open row of the status.
action_of <- function(row, lines) {
  detail <- row$Detail
  section <- section_title(row$Section)
  # an entry of adrg.yml for this item, or one named in the detail
  setting <- item_setting(row$Item)
  if (is.na(setting)) {
    found <- regmatches(detail, regexpr("(?<=`)[a-z_]+(?=:`)", detail, perl = TRUE))
    setting <- if (length(found)) found else NA_character_
  }
  unset_path <- grepl("Set paths\\.|Set the paths|is not set in adrg.yml", detail)

  if (row$Type == "Hand-written" || grepl("No section describes|the template still prints a prompt", detail)) {
    # numbered headings are written without their number; appendices with it
    line <- heading_line(lines, section) %|NA|% heading_line(lines, row$Section)
    return(list(kind = "Write", title = section, line = line))
  }
  if (row$Type == "Suggested answer") {
    question <- check_questions()$id[match(row$Item, check_questions()$question)]
    kind <- if (row$Status == "To confirm") {
      "Confirm"
    } else if (grepl("^Could not be checked:", detail)) {
      "Check"
    } else if (unset_path) {
      "Connect"
    } else {
      "Fill in"
    }
    return(list(kind = kind, title = row$Item, setting = if (kind == "Check") "paths" else "answers", question = question))
  }
  kind <- if (row$Status == "To confirm") {
    "Confirm"
  } else if (grepl("^Set paths\\.|is not set in adrg.yml", detail)) {
    "Connect"
  } else if (grepl("Could not be generated|check the study files", detail)) {
    "Check"
  } else {
    "Fill in"
  }
  list(kind = kind, title = row$Item, setting = if (kind == "Connect") "paths" else setting)
}

# The adrg.yml entry that completes a generated item.
item_setting <- function(item) {
  entries <- generators()
  found <- Filter(function(e) identical(e$item, item), entries)
  if (length(found)) {
    return(found[[1]]$settings %||% NA_character_)
  }
  switch(item,
    "Protocol number, title and versions" = "protocol",
    "Sections that describe each dataset" = "datasets",
    NA_character_
  )
}

# "3.4 Participant Issues" -> "3.4"; "Appendix I: Macros" -> "Appendix I"
section_number <- function(section) {
  pattern <- "^(([0-9]+\\.)*[0-9]+|Appendix [IVX]+):?\\s.*$"
  ifelse(grepl(pattern, section), sub(pattern, "\\1", section), "")
}

section_title <- function(section) {
  sub("^(([0-9]+\\.)*[0-9]+|Appendix [IVX]+:?)\\s+", "", section)
}

# The line of the heading with this title, as written in the file.
heading_line <- function(lines, title) {
  headings <- sub("\\s*\\{[^}]*\\}\\s*$", "", sub("^#+\\s+", "", lines))
  headings <- trimws(gsub("\\", "", gsub("&nbsp;", " ", headings, fixed = TRUE), fixed = TRUE))
  found <- which(grepl("^#{1,6}\\s", lines) & headings == title)
  if (length(found)) found[1] else NA_integer_
}

#' @export
format.adrg_actions <- function(x, ...) {
  if (!nrow(x)) {
    return("Nothing left to do.")
  }
  lines <- character()
  for (kind in levels(x$kind)) {
    rows <- x[x$kind == kind, , drop = FALSE]
    if (!nrow(rows)) next
    lines <- c(lines, if (length(lines)) "", sprintf("%s (%d)", kind, nrow(rows)))
    label <- ifelse(nzchar(rows$section), paste0(rows$section, "  ", rows$title), rows$title)
    lines <- c(lines, as.vector(rbind(sprintf("- [ ] %s", label), sprintf("      %s", rows$detail))))
  }
  lines
}

#' @export
print.adrg_actions <- function(x, ...) {
  counts <- table(x$kind)
  cat(sprintf("ADRG: %d actions open (%s)\n\n", nrow(x), paste(
    sprintf("%s %d", names(counts), counts)[counts > 0],
    collapse = ", "
  )))
  cat(format(x), sep = "\n")
  invisible(x)
}
