#' Completion status of an ADRG
#'
#' Reads an ADRG written from the Quarto template and reports, section by
#' section, what is generated, what is waiting for confirmation and what is
#' still to do. Use it as the to-do list for a study's ADRG.
#'
#' Each row is one item of a section, of one of three types:
#'
#' * `Generated`: a table built by adrgOS from the study's files and `adrg.yml`.
#'   It is `To do` while its paths are not set or cells that the author must
#'   supply are empty.
#' * `Suggested answer`: a yes/no question checked by [adrg_checks()]. It is
#'   `To confirm` until the answer is given under `answers:` in `adrg.yml`.
#' * `Hand-written`: the text of the section. It is `To do` while prompts of the
#'   blank template remain (text such as `(insert your text here)` or
#'   `<Yes/No>`, empty table rows, labels with nothing after them).
#'
#' Any item that contains the words "To confirm" is reported as `To confirm`,
#' so authors can mark open points in the text or in `adrg.yml` and find them
#' again here.
#'
#' The status shows what remains to be filled in. It does not judge whether
#' what has been written is correct or sufficient.
#'
#' @param qmd Path to the ADRG Quarto file.
#' @param config Path to the settings file. The default is `adrg.yml` beside
#'   `qmd`.
#'
#' @return A data frame of class `adrg_status` with the columns `Section`,
#'   `Item`, `Type`, `Status` (`Done`, `To confirm` or `To do`) and `Detail`.
#' @export
adrg_status <- function(qmd = "adrg.qmd", config = file.path(dirname(qmd), "adrg.yml")) {
  if (!file.exists(qmd)) {
    stop("ADRG file not found: ", qmd, call. = FALSE)
  }
  old <- options(adrgOS.draft = getOption("adrgOS.draft"))
  on.exit(options(old), add = TRUE)
  status_of(read_qmd(qmd), adrg_config(config))
}

#' @export
print.adrg_status <- function(x, ...) {
  counts <- table(factor(x$Status, levels = c("Done", "To confirm", "To do")))
  cat(sprintf(
    "ADRG completion: %d done, %d to confirm, %d to do\n",
    counts[["Done"]], counts[["To confirm"]], counts[["To do"]]
  ))
  open <- x[x$Status != "Done", , drop = FALSE]
  for (i in seq_len(nrow(open))) {
    cat(sprintf(
      "\n[%s] %s\n  %s (%s)\n  %s\n",
      open$Status[i], open$Section[i], open$Item[i], tolower(open$Type[i]), open$Detail[i]
    ))
  }
  invisible(x)
}

#' Print the completion status inside a draft ADRG
#'
#' For use in a code chunk of the Quarto template. When `draft: true` is set in
#' `adrg.yml`, prints the result of [adrg_status()] for the document being
#' rendered as a section at the start of the document. Otherwise prints
#' nothing.
#'
#' In draft mode [adrg_table()] and [adrg_answer()] also add a note in square
#' brackets after each generated table and confirmed answer, saying where the
#' content comes from.
#'
#' @param study The settings returned by [adrg_config()].
#' @param input The file being rendered.
#'
#' @return A character string of class `knit_asis`.
#' @export
adrg_draft_report <- function(study, input = knitr::current_input(dir = TRUE)) {
  if (!isTRUE(study$draft) || is.null(input) || !file.exists(input)) {
    return(knitr::asis_output(""))
  }
  status <- status_of(read_qmd(input), study)
  counts <- table(factor(status$Status, levels = c("Done", "To confirm", "To do")))
  intro <- sprintf(
    paste(
      "This document is a draft: %d items are done, %d are to confirm and %d are to do.",
      "Notes in square brackets mark content that adrgOS generated.",
      "Set `draft: false` in adrg.yml to remove this section and the notes."
    ),
    counts[["Done"]], counts[["To confirm"]], counts[["To do"]]
  )
  status$Status <- ifelse(status$Status == "Done", status$Status, paste0("**", status$Status, "**"))
  table <- adrg_table(status, widths = c(21, 23, 13, 13, 30))
  knitr::asis_output(paste0(
    "\n# Draft: Completion Status {.unnumbered}\n\n", intro, "\n", table, "\n"
  ))
}

# The tables adrgOS generates: what each needs and which cells the author must
# not leave empty.
generators <- function() {
  all_columns <- function(data) names(data)
  list(
    adrg_standards = list(
      item = "Standards and dictionary inventory", paths = c("define", "sdtm_define"),
      settings = "standards", source = "the define.xml files",
      # one define.xml can describe both the tabulation and the analysis data
      optional = "sdtm_define",
      rows = function(data) !grepl("optional", data[[1]]), columns = function(data) "Versions Used"
    ),
    adrg_estimands = list(
      item = "Estimands and estimators table", paths = character(), settings = "estimands",
      source = NULL, columns = all_columns,
      none = "List the estimands under `estimands:` in adrg.yml, or replace the table with text if none are defined."
    ),
    adrg_source_data = list(
      item = "Source data table", paths = "programs", source = "the analysis dataset programs",
      columns = function(data) character()
    ),
    adrg_core_variables = list(
      item = "Core variables table", paths = "define", source = "the ADaM define.xml",
      columns = all_columns
    ),
    adrg_data_dependencies = list(
      item = "Data dependencies table", paths = "programs", source = "the analysis dataset programs",
      columns = function(data) character()
    ),
    adrg_datasets = list(
      item = "Analysis dataset inventory", paths = "define", settings = "datasets",
      source = "the ADaM define.xml",
      incomplete = function(data) rowSums(data[, 3:6, drop = FALSE] != "") == 0 | data$Class == "",
      needs_sections = TRUE
    ),
    adrg_conformance_inputs = list(
      item = "Conformance inputs table", paths = character(), settings = "conformance",
      source = "the validation report", columns = all_columns
    ),
    adrg_issues = list(
      item = "Issues summary table", paths = "issues", settings = "issues",
      source = "the validation report", columns = function(data) "Explanation"
    ),
    adrg_environment = list(
      item = "Software table", paths = "lockfile", settings = "environment",
      settings_sufficient = TRUE,
      source = "the lockfile", columns = function(data) "Value"
    ),
    adrg_dataset_programs = list(
      item = "Analysis dataset programs table", paths = "programs",
      source = "the analysis dataset programs", columns = all_columns
    ),
    adrg_output_programs = list(
      item = "Analysis output programs table", paths = "programs", settings = "outputs",
      source = "the analysis output programs", columns = function(data) c("Output Number", "Title")
    ),
    adrg_packages = list(
      item = "Packages table", paths = c("programs", "lockfile"), settings = "packages",
      source = "the analysis programs, the lockfile",
      columns = function(data) grep("depend", names(data), ignore.case = TRUE, value = TRUE, invert = TRUE)
    )
  )
}

# Where a generated table comes from, for the note printed in draft mode.
generator_source <- function(name) {
  entry <- generators()[[name]]
  if (is.null(entry)) {
    return(NULL)
  }
  from <- c(entry$source, if (!is.null(entry$settings)) sprintf("`%s:` in adrg.yml", entry$settings))
  paste(from, collapse = " and ")
}

draft_note <- function(text) {
  if (!isTRUE(getOption("adrgOS.draft")) || is.null(text)) {
    return("")
  }
  paste0("\n*[Draft note: ", text, "]*\n")
}

# The name of the function a call calls, with or without `adrgOS::`.
call_name <- function(call) {
  fn <- call[[1]]
  if (is.call(fn) && identical(fn[[1]], as.name("::"))) {
    fn <- fn[[3]]
  }
  if (is.name(fn)) as.character(fn) else ""
}

# Reads a qmd file, with the files it includes in place.
read_qmd <- function(path) {
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  include <- "^\\s*\\{\\{<\\s*include\\s+(\\S+)\\s*>\\}\\}\\s*$"
  unlist(lapply(lines, function(line) {
    file <- file.path(dirname(path), sub(include, "\\1", line))
    if (grepl(include, line) && file.exists(file)) read_qmd(file) else line
  }))
}

# Splits the document into sections, each with its text and its code.
qmd_sections <- function(lines) {
  if (length(lines) && grepl("^---\\s*$", lines[1])) {
    end <- which(grepl("^---\\s*$", lines))[2]
    lines <- lines[-seq_len(end)]
  }
  text <- paste(lines, collapse = "\n")
  lines <- strsplit(gsub("<!--.*?-->", "", text), "\n", fixed = TRUE)[[1]]

  fence <- grepl("^\\s*```", lines)
  in_code <- cumsum(fence) %% 2 == 1 | fence
  heading <- !in_code & grepl("^#{1,6}\\s", lines)

  counters <- integer(6)
  sections <- list()
  current <- NULL
  for (i in seq_along(lines)) {
    if (heading[i]) {
      if (!is.null(current)) sections[[length(sections) + 1]] <- current
      level <- nchar(sub("^(#+).*", "\\1", lines[i]))
      title <- sub("^#+\\s+", "", lines[i])
      unnumbered <- grepl("\\{[^}]*(\\.unnumbered|[ {]-)[^}]*\\}\\s*$", title)
      title <- gsub("&nbsp;", " ", sub("\\s*\\{[^}]*\\}\\s*$", "", title), fixed = TRUE)
      title <- trimws(gsub("\\", "", title, fixed = TRUE))
      if (!unnumbered) {
        counters[level] <- counters[level] + 1
        counters[seq_along(counters) > level] <- 0
        title <- paste(paste(counters[seq_len(level)], collapse = "."), title)
      }
      current <- list(title = title, text = character(), code = character())
    } else if (!is.null(current)) {
      if (in_code[i]) {
        if (!fence[i]) current$code <- c(current$code, lines[i])
        if (fence[i]) current$text <- c(current$text, "```")
      } else {
        current$text <- c(current$text, lines[i])
      }
    }
  }
  if (!is.null(current)) sections[[length(sections) + 1]] <- current
  sections
}

# The adrgOS calls in a section's code: generated tables and checked answers.
section_calls <- function(code) {
  parsed <- tryCatch(parse(text = code, keep.source = FALSE), error = function(e) expression())
  found <- list()
  walk <- function(e, empty_text = NULL) {
    if (!is.call(e)) {
      return()
    }
    nm <- call_name(e)
    if (nm == "adrg_table") {
      matched <- tryCatch(match.call(adrg_table, e), error = function(err) NULL)
      if (!is.null(matched$empty_text) && is.character(matched$empty_text) && length(matched$empty_text) == 1) {
        empty_text <- matched$empty_text
      }
    }
    if (nm %in% c(names(generators()), "adrg_answer", "adrg_protocol", "adrg_dataset_sections")) {
      if (!is.null(empty_text)) {
        attr(e, "empty_text") <- empty_text
      }
      found[[length(found) + 1]] <<- e
      return()
    }
    for (i in seq_along(e)) {
      if (is.call(e[[i]])) walk(e[[i]], empty_text)
    }
  }
  for (e in as.list(parsed)) walk(e)
  found
}

empty_cells <- function(x) is.na(x) | !nzchar(trimws(as.character(x)))

template_prompt_pattern <- function() {
  paste0(
    "\\\\<.*\\\\>|\\((insert|Insert a|Text here|Text and/or table here|Note changes in|See ADRG Completion|",
    "A new section is required|In general, SAS programs|If yes, describe|if Yes, answer)|",
    "^Include (the following text|all objectives)"
  )
}

generated_status <- function(name, call, env, study) {
  entry <- generators()[[name]]
  row <- function(status, detail) list(Item = entry$item, Type = "Generated", Status = status, Detail = detail)
  settings <- if (is.null(entry$settings)) "" else sprintf("`%s:`", entry$settings)

  missing <- setdiff(entry$paths, names(study$paths))
  unset <- paste0("paths.", missing, collapse = " and ")
  has_settings <- !is.null(entry$settings) && length(compact(study[[entry$settings]])) > 0
  if (length(entry$paths) && length(missing) == length(entry$paths) &&
    !(isTRUE(entry$settings_sufficient) && has_settings)) {
    return(row("To do", sprintf("Set %s in adrg.yml.", unset)))
  }
  if (isTRUE(entry$settings_sufficient) && has_settings) {
    missing <- character()
  }
  missing <- setdiff(missing, entry$optional)
  unset <- paste0("paths.", missing, collapse = " and ")
  data <- tryCatch(eval(call, env), error = function(e) e)
  if (inherits(data, "error")) {
    return(row("To do", paste("Could not be generated:", conditionMessage(data))))
  }

  if (!is.null(entry$none) && nrow(data) == 0) {
    return(row("To do", entry$none))
  }
  empty_text <- attr(call, "empty_text")
  if (nrow(data) == 0 && !is.null(empty_text) && grepl(template_prompt_pattern(), empty_text)) {
    return(row(
      "To do",
      "No rows found; the template still prints a prompt. Replace the chunk or `empty_text` in adrg.qmd."
    ))
  }
  incomplete <- if (!is.null(entry$incomplete)) {
    entry$incomplete(data)
  } else {
    cells <- vapply(data[, entry$columns(data), drop = FALSE], empty_cells, logical(nrow(data)))
    keep <- if (is.null(entry$rows)) rep(TRUE, nrow(data)) else entry$rows(data)
    rowSums(matrix(cells, nrow = nrow(data))) > 0 & keep
  }
  problems <- c(
    if (length(missing)) sprintf("%s is not set in adrg.yml.", unset),
    if (any(incomplete)) {
      sprintf(
        "%d of %d rows incomplete (%s); %s.",
        sum(incomplete), nrow(data), paste(data[[1]][incomplete], collapse = ", "),
        if (nzchar(settings)) paste("complete them under", settings, "in adrg.yml") else "check the study files"
      )
    }
  )
  if (isTRUE(entry$needs_sections) && !isTRUE(env$sections_generated)) {
    described <- sub("^\\[?([A-Za-z0-9]+).*", "\\1", data[[1]])
    absent <- described[nzchar(described) & !paste0("sec-", tolower(described)) %in% env$sections]
    if (length(absent)) {
      problems <- c(problems, sprintf(
        "No section describes: %s. Add a heading for each, with an identifier such as {#sec-%s}.",
        paste(absent, collapse = ", "), tolower(absent[1])
      ))
    }
  }
  problems <- gsub("\\[([^]]*)\\]\\([^)]*\\)[^,)]*", "\\1", problems)
  if (length(problems)) {
    return(row("To do", paste(problems, collapse = " ")))
  }
  to_confirm <- sum(vapply(data, function(x) sum(grepl("To confirm", x, fixed = TRUE)), numeric(1)))
  if (to_confirm) {
    return(row("To confirm", sprintf(ngettext(to_confirm, "%d cell is marked \"To confirm\".", "%d cells are marked \"To confirm\"."), to_confirm)))
  }
  from <- generator_source(name)
  detail <- if (nrow(data)) sprintf("%d rows, from %s.", nrow(data), from) else sprintf("No rows found in %s.", from)
  row("Done", gsub("`", "", detail, fixed = TRUE))
}

answer_status <- function(call, env) {
  id <- tryCatch(eval(call[[3]], env), error = function(e) NA_character_)
  check <- env$checks[env$checks$id %in% id, , drop = FALSE]
  if (nrow(check) != 1) {
    return(NULL)
  }
  row <- function(status, detail) {
    list(Item = check$question, Type = "Suggested answer", Status = status, Detail = detail)
  }
  key <- sprintf("answers.%s", check$id)
  if (!is.na(check$confirmed)) {
    if (grepl("To confirm", check$confirmed, fixed = TRUE)) {
      row("To confirm", sprintf("The answer in adrg.yml (%s) is marked \"To confirm\".", key))
    } else {
      row("Done", "Answered in adrg.yml.")
    }
  } else if (!is.null(check$error) && !is.na(check$error)) {
    row("To do", paste("Could not be checked:", check$error))
  } else if (!is.na(check$answer)) {
    row("To confirm", sprintf("The files suggest: %s. Confirm under %s in adrg.yml.", check$answer, key))
  } else if (!is.na(check$evidence)) {
    row("To do", sprintf("The files give evidence but no answer. Answer under %s in adrg.yml.", key))
  } else {
    row("To do", sprintf("Set the paths in adrg.yml for a suggestion, or answer under %s.", key))
  }
}

# Prompts of the blank template that are still in a section's text.
text_status <- function(text) {
  text <- text[nzchar(trimws(text)) & !grepl("^:\\s*\\{", text)]
  # a section that holds only code has no text of its own
  if (!any(text != "```")) {
    return(NULL)
  }
  prompt <- template_prompt_pattern()
  starts_content <- function(line) grepl("^\\s*([-*+|(`]|[0-9]+\\.)", line)
  # a short label with nothing after it, such as "Protocol Title:"
  label <- grepl(":\\s*$", text) & nchar(text) < 40 & !grepl("^\\s*[|+]", text) &
    !c(starts_content(text[-1]), FALSE)
  label <- label[text != "```"]
  text <- text[text != "```"]
  empty_row <- grepl("^\\|[ |]*\\|\\s*$", text)
  prompts <- sum(grepl(prompt, text)) + sum(label)
  to_confirm <- sum(grepl("To confirm", text, fixed = TRUE))

  detail <- c(
    if (prompts) sprintf(ngettext(prompts, "%d template prompt remains.", "%d template prompts remain."), prompts),
    if (any(empty_row)) "A table has empty rows.",
    if (to_confirm) sprintf(ngettext(to_confirm, "%d point is marked \"To confirm\".", "%d points are marked \"To confirm\"."), to_confirm)
  )
  status <- if (prompts || any(empty_row)) "To do" else if (to_confirm) "To confirm" else "Done"
  list(
    Item = "Text", Type = "Hand-written", Status = status,
    Detail = if (length(detail)) paste(detail, collapse = " ") else "Written."
  )
}

# Runs adrg_checks() with each input and check isolated so that one unreadable
# file does not hide the rest of the document's completion status.
safe_checks <- function(study) {
  checks <- check_questions()
  define <- study$paths$define
  adam <- study$paths$adam
  sdtm <- study$paths$sdtm
  programs <- study$paths$programs
  patterns <- utils::modifyList(
    list(datasets = "^ad.*\\.[rR]$", outputs = "^tlf.*\\.[rR]$"),
    as.list(study$programs)
  )
  read_safe <- function(expr) tryCatch(expr, error = function(e) e)
  variables <- if (is.null(define)) NULL else read_safe(analysis_variables(define))
  adsl <- read_safe(read_dataset(adam, "adsl"))
  dm <- read_safe(read_dataset(sdtm, "dm"))
  ts <- read_safe(read_dataset(sdtm, "ts"))

  run_check <- function(expr, inputs = list()) {
    errs <- Filter(function(x) inherits(x, "error"), inputs)
    if (length(errs)) {
      return(list(error = conditionMessage(errs[[1]])))
    }
    tryCatch(expr, error = function(e) list(error = conditionMessage(e)))
  }
  results <- list(
    arm_trtp = run_check(check_arm_trtp(adsl), list(adsl)),
    actarm_trta = run_check(check_actarm_trta(adsl, dm), list(adsl, dm)),
    planned_actual = run_check(check_planned_actual(programs, patterns$outputs)),
    treatment_grouping = run_check(check_treatment_grouping(variables), list(variables)),
    windowing = run_check(check_windowing(variables), list(variables)),
    unscheduled_visits = run_check(check_unscheduled_visits(adam)),
    date_imputation = run_check(check_date_imputation(variables), list(variables)),
    intermediate_datasets = run_check(check_intermediate_datasets(programs, patterns$datasets, define)),
    screen_failures = run_check(check_screen_failures(adsl, dm), list(adsl, dm)),
    ongoing_study = run_check(check_ongoing_study(ts), list(ts))
  )
  checks$answer <- vapply(checks$id, function(id) results[[id]]$answer %||% NA_character_, character(1))
  checks$evidence <- vapply(checks$id, function(id) results[[id]]$evidence %||% NA_character_, character(1))
  checks$error <- vapply(checks$id, function(id) results[[id]]$error %||% NA_character_, character(1))
  checks$confirmed <- vapply(checks$id, function(id) as.character(study$answers[[id]] %||% NA_character_), character(1))
  checks
}

status_of <- function(lines, study) {
  env <- new.env(parent = environment(adrg_status))
  env$study <- study
  env$programs <- paste(c(study$programs$datasets, study$programs$outputs, study$programs$helpers), collapse = "|")
  env$checks <- safe_checks(study)

  env$sections <- section_ids(lines)
  env$sections_generated <- sections_generated(lines)

  rows <- list()
  for (section in qmd_sections(lines)) {
    items <- lapply(section_calls(section$code), function(call) {
      name <- call_name(call)
      switch(name,
        adrg_answer = answer_status(call, env),
        adrg_protocol = protocol_status(call, env),
        adrg_dataset_sections = sections_status(study),
        generated_status(name, call, env, study)
      )
    })
    items <- c(items, list(text_status(section$text)))
    for (item in Filter(Negate(is.null), items)) {
      rows[[length(rows) + 1]] <- c(list(Section = section$title), item)
    }
  }
  status <- do.call(rbind, lapply(rows, as.data.frame, stringsAsFactors = FALSE))
  if (is.null(status)) {
    status <- data.frame(
      Section = character(), Item = character(), Type = character(),
      Status = character(), Detail = character(), stringsAsFactors = FALSE
    )
  }
  rownames(status) <- NULL
  class(status) <- c("adrg_status", "data.frame")
  status
}

protocol_status <- function(call, env) {
  values <- tryCatch(attr(eval(call, env), "values"), error = function(e) NULL)
  row <- function(status, detail) {
    list(Item = "Protocol number, title and versions", Type = "Generated", Status = status, Detail = detail)
  }
  if (is.null(values)) {
    return(row("To do", "Could not be generated."))
  }
  empty <- names(values)[!nzchar(unlist(values))]
  if (length(empty)) {
    return(row("To do", sprintf(
      "Not known: %s. Set paths.define and paths.sdtm, or give them under `protocol:` in adrg.yml.",
      paste(empty, collapse = ", ")
    )))
  }
  if (any(grepl("To confirm", unlist(values), fixed = TRUE))) {
    return(row("To confirm", "A value is marked \"To confirm\"."))
  }
  row("Done", "From the define.xml, the TS dataset and protocol: in adrg.yml.")
}

sections_status <- function(study) {
  row <- function(status, detail) {
    list(Item = "Sections that describe each dataset", Type = "Generated", Status = status, Detail = detail)
  }
  if (is.null(study$paths$define)) {
    return(row("To do", "Set paths.define in adrg.yml."))
  }
  meta <- tryCatch(read_define(study$paths$define), error = function(e) e)
  if (inherits(meta, "error")) {
    return(row("To do", paste("Could not be generated:", conditionMessage(meta))))
  }
  names <- analysis_datasets(meta$datasets)$name
  filled <- function(field) {
    vapply(names, function(n) {
      nzchar(trimws(paste(as.character(unlist(study$datasets[[n]][[field]] %||% "")), collapse = "")))
    }, logical(1))
  }
  described <- filled("description")
  imputed <- filled("date_imputation")
  problems <- c(
    if (any(!described)) {
      sprintf(
        "%d of %d datasets have no description (%s); give `description:` for each under `datasets:` in adrg.yml.",
        sum(!described), length(names), paste(names[!described], collapse = ", ")
      )
    },
    if (any(!imputed)) {
      sprintf(
        "%d of %d datasets have no date imputation rules (%s); give `date_imputation:` (or state not applicable) under `datasets:` in adrg.yml.",
        sum(!imputed), length(names), paste(names[!imputed], collapse = ", ")
      )
    }
  )
  if (length(problems)) {
    return(row("To do", paste(problems, collapse = " ")))
  }
  text <- unlist(lapply(study$datasets[names], function(d) c(d$description, d$date_imputation)))
  if (any(grepl("To confirm", text, fixed = TRUE))) {
    return(row("To confirm", "A description is marked \"To confirm\"."))
  }
  row("Done", sprintf("%d sections, from the ADaM define.xml and datasets: in adrg.yml.", length(names)))
}
