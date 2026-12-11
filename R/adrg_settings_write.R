#' Update entries of the study settings file
#'
#' Writes entries of `adrg.yml` and leaves the rest of the file as it is,
#' including the comments that describe each entry. An entry given here
#' replaces the entry of the same name; entries not given are not touched.
#'
#' Where an entry is a list of single values whose lines are each on one line,
#' such as `paths:` in the template, each value is replaced in place, so the
#' comment after it is kept. Other entries are written out again in full.
#'
#' @param values Named list of entries, as [adrg_config()] would read them.
#'   `NULL` or an empty value leaves the entry empty.
#' @param path Path to the settings file. It is created if it does not exist.
#'
#' @return `path`, invisibly.
#' @export
#' @examples
#' path <- tempfile(fileext = ".yml")
#' adrg_update_config(list(paths = list(define = "define.xml"), draft = TRUE), path)
#' readLines(path)
adrg_update_config <- function(values, path = "adrg.yml") {
  if (!is.list(values) || is.null(names(values)) || any(!nzchar(names(values)))) {
    stop("`values` must be a named list.", call. = FALSE)
  }
  lines <- if (file.exists(path)) readLines(path, warn = FALSE) else character()
  for (key in names(values)) {
    lines <- set_entry(lines, key, values[[key]])
  }
  writeLines(lines, path)
  invisible(path)
}

# Replaces the top-level entry `key` in the lines of a YAML file, or appends it.
set_entry <- function(lines, key, value) {
  value <- compact(value)
  start <- which(startsWith(lines, paste0(key, ":")))[1]
  if (is.na(start)) {
    gap <- if (length(lines) && nzchar(lines[length(lines)])) "" else character()
    return(c(lines, gap, entry_lines(key, value)))
  }
  end <- entry_end(lines, start)
  body <- lines[seq_len(end - start) + start]
  new <- update_in_place(lines[start], body, value) %||% entry_lines(key, value)
  c(lines[seq_len(start - 1)], new, lines[-seq_len(end)])
}

# Last line of the entry that starts at `start`: the lines after it that are
# indented or list items, and the blank lines between them.
entry_end <- function(lines, start) {
  inside <- grepl("^([[:space:]]+[^[:space:]]|-)", lines)
  end <- start
  i <- start + 1
  while (i <= length(lines)) {
    if (inside[i]) {
      end <- i
    } else if (nzchar(trimws(lines[i]))) {
      break
    }
    i <- i + 1
  }
  end
}

entry_lines <- function(key, value) {
  if (is.null(value)) {
    return(paste0(key, ":"))
  }
  text <- yaml::as.yaml(stats::setNames(list(value), key), indent.mapping.sequence = TRUE, handlers = yaml_handlers())
  strsplit(sub("\n$", "", text), "\n", fixed = TRUE)[[1]]
}

# For a list of single values, sets each value on its own line and keeps the
# comment after it. Returns NULL when the entry cannot be updated this way.
update_in_place <- function(head, body, value) {
  if (!is.null(value) && (!is.list(value) || is.null(names(value)))) {
    return(NULL)
  }
  value <- value %||% list()
  scalar <- vapply(value, function(v) is.atomic(v) && length(v) == 1 && !grepl("\n", v), logical(1))
  pattern <- "^(  )([A-Za-z0-9_.-]+):(.*)$"
  content <- body[nzchar(trimws(body)) & !grepl("^[[:space:]]*#", body)]
  if (!all(scalar) || !length(content) || !all(grepl(pattern, content)) ||
    grepl(":[[:space:]]*[^#[:space:]]", head)) {
    return(NULL)
  }
  names_in_file <- sub(pattern, "\\2", content)
  rest <- sub(pattern, "\\3", content)
  values_in_file <- vapply(rest, function(r) split_comment(r)[["value"]], character(1))
  if (any(grepl("^[|>]", values_in_file))) {
    return(NULL)
  }

  drop <- rep(FALSE, length(body))
  for (i in seq_along(body)) {
    if (!grepl(pattern, body[i])) next
    name <- sub(pattern, "\\2", body[i])
    parts <- split_comment(sub(pattern, "\\3", body[i]))
    if (same_value(parts[["value"]], value[[name]])) next
    if (is.null(value[[name]]) && !nzchar(parts[["comment"]])) {
      drop[i] <- TRUE
      next
    }
    text <- paste0("  ", name, ":")
    if (!is.null(value[[name]])) {
      text <- paste0(text, " ", yaml_scalar(value[[name]], like = parts[["value"]]))
    }
    if (nzchar(parts[["comment"]])) {
      # keep the comment in its column when the new value leaves room
      column <- regexpr("#", body[i], fixed = TRUE)
      text <- paste0(formatC(text, width = -max(nchar(text) + 1, column - 1)), parts[["comment"]])
    }
    body[i] <- text
  }
  body <- body[!drop]
  added <- setdiff(names(value), names_in_file)
  quoted <- values_in_file[nzchar(values_in_file)][1]
  extra <- vapply(added, function(n) paste0("  ", n, ": ", yaml_scalar(value[[n]], like = quoted)), character(1))
  # keep blank lines and comments that follow the entry after the new values
  last <- max(c(0, which(nzchar(trimws(body)) & !grepl("^[[:space:]]*#", body))))
  c(sub(":.*$", ":", head), body[seq_len(last)], extra, body[-seq_len(last)])
}

# Splits the text after "name:" into the value and a trailing comment.
split_comment <- function(text) {
  value <- trimws(text)
  comment <- ""
  if (startsWith(value, "#")) {
    return(c(value = "", comment = value))
  }
  quoted <- regmatches(value, regexpr("^(\"([^\"\\\\]|\\\\.)*\"|'([^']|'')*')", value))
  head <- if (length(quoted)) quoted else ""
  tail <- substring(value, nchar(head) + 1)
  at <- regexpr("[[:space:]]#", tail)
  if (at > 0) {
    comment <- substring(tail, at)
    tail <- substring(tail, 1, at - 1)
  }
  c(value = trimws(paste0(head, tail)), comment = trimws(comment))
}

# Whether the text of a value in the file reads as `value`.
same_value <- function(text, value) {
  old <- if (nzchar(text)) tryCatch(yaml::yaml.load(text), error = function(e) NA) else NULL
  identical(as.character(unlist(old)), as.character(unlist(value)))
}

# A value as YAML text, quoted in the style of `like` when that is quoted.
yaml_scalar <- function(x, like = NA) {
  like <- if (is.na(like) || is.null(like)) "" else like
  if (is.character(x) && startsWith(like, "\"")) {
    return(paste0("\"", gsub("([\"\\\\])", "\\\\\\1", x), "\""))
  }
  if (is.character(x) && startsWith(like, "'")) {
    return(paste0("'", gsub("'", "''", x, fixed = TRUE), "'"))
  }
  sub("\n$", "", yaml::as.yaml(x, handlers = yaml_handlers()))
}

# Writes logical values as true and false, as in the template.
yaml_handlers <- function() {
  list(logical = function(x) {
    out <- ifelse(x, "true", "false")
    class(out) <- "verbatim"
    out
  })
}

# Drops empty values from nested lists: NULL, NA, "" and empty lists.
compact <- function(x) {
  if (is.list(x)) {
    x <- lapply(x, compact)
    keep <- !vapply(x, is.null, logical(1))
    x <- x[keep]
    if (!length(x)) NULL else x
  } else if (is.null(x) || !length(x) || all(is.na(x)) || (is.character(x) && all(!nzchar(trimws(x))))) {
    NULL
  } else if (is.character(x)) {
    x[nzchar(trimws(x)) & !is.na(x)]
  } else {
    x
  }
}
