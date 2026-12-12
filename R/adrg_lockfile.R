# Reads a lockfile into one shape, whatever tool wrote it: a list with `R`
# (`Version`, `Repositories`), `Packages` (each with `Version`, `Source` and
# `Requirements`) and `Tool`, the name of the package management tool.
#
# Two formats are read: the JSON lockfile of renv, and the TOML lockfile of uvr
# (`uvr.lock`).
read_lock <- function(lockfile) {
  if (!file.exists(lockfile)) {
    stop("Lockfile not found: ", lockfile, call. = FALSE)
  }
  lines <- readLines(lockfile, warn = FALSE, encoding = "UTF-8")
  first <- trimws(lines[nzchar(trimws(lines))][1])
  if (is.na(first)) {
    stop("Lockfile is empty: ", lockfile, call. = FALSE)
  }
  if (startsWith(first, "{")) {
    lock <- jsonlite::read_json(lockfile)
    lock$Tool <- "renv"
    return(lock)
  }
  if (startsWith(first, "[")) {
    return(read_uvr_lock(lines))
  }
  stop(
    "Lockfile format not recognised: ", lockfile,
    ". adrgOS reads renv lockfiles (JSON) and uvr lockfiles (TOML).",
    call. = FALSE
  )
}

# The part of TOML that uvr.lock uses: tables, arrays of tables, strings and
# arrays of strings.
read_uvr_lock <- function(lines) {
  lines <- trimws(lines)
  lines <- lines[nzchar(lines) & !startsWith(lines, "#")]
  unquote <- function(x) gsub("^[\"']|[\"'],?$", "", trimws(x))

  tables <- list()
  current <- NULL
  array_key <- NULL
  for (line in lines) {
    if (!is.null(array_key)) {
      if (startsWith(line, "]")) {
        array_key <- NULL
      } else {
        current$values[[array_key]] <- c(current$values[[array_key]], unquote(line))
      }
    } else if (grepl("^\\[+[^]]+\\]+$", line)) {
      if (!is.null(current)) tables[[length(tables) + 1]] <- current
      current <- list(name = gsub("^\\[+|\\]+$", "", line), values = list())
    } else if (grepl("=", line, fixed = TRUE) && !is.null(current)) {
      key <- trimws(sub("=.*", "", line))
      value <- trimws(sub("^[^=]*=", "", line))
      if (value == "[") {
        array_key <- key
        current$values[[key]] <- character()
      } else if (startsWith(value, "[")) {
        items <- strsplit(gsub("^\\[|\\]$", "", value), ",", fixed = TRUE)[[1]]
        current$values[[key]] <- unquote(items[nzchar(trimws(items))])
      } else {
        current$values[[key]] <- unquote(value)
      }
    }
  }
  if (!is.null(current)) tables[[length(tables) + 1]] <- current

  names <- vapply(tables, function(t) t$name, character(1))
  packages <- lapply(tables[names == "package"], function(t) {
    source <- tolower(t$values$source %||% "")
    list(
      Package = t$values$name,
      Version = t$values$version,
      Source = if (source == "cran") "Repository" else if (source == "bioconductor") "Bioconductor" else source,
      Repository = if (source == "cran") "CRAN",
      Requirements = as.list(unique(t$values$requires))
    )
  })
  names(packages) <- vapply(packages, function(p) p$Package %||% "", character(1))
  r <- tables[names == "r"]
  list(
    R = list(Version = if (length(r)) r[[1]]$values$version else NULL),
    Packages = packages,
    Tool = "uvr"
  )
}
