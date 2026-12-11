# Study-level metadata from a define.xml file: the standard it follows, the
# standards and dictionaries it lists, and its datasets.
read_define <- function(path) {
  if (!file.exists(path)) {
    stop("Define.xml file not found at: ", path, call. = FALSE)
  }
  doc <- xml2::xml_ns_strip(xml2::read_xml(path))
  mdv <- xml2::xml_find_first(doc, "//MetaDataVersion")

  standards <- xml2::xml_find_all(
    doc, "//*[local-name()='Standards']/*[local-name()='Standard']"
  )
  dictionaries <- xml2::xml_find_all(doc, "//ExternalCodeList")
  groups <- xml2::xml_find_all(doc, "//ItemGroupDef")

  # key variables, in key order, and the comment attached to each dataset
  item_names <- stats::setNames(
    xml2::xml_attr(xml2::xml_find_all(doc, "//ItemDef"), "Name"),
    xml2::xml_attr(xml2::xml_find_all(doc, "//ItemDef"), "OID")
  )
  keys <- vapply(groups, function(group) {
    refs <- xml2::xml_find_all(group, "./ItemRef[@KeySequence]")
    order <- order(as.numeric(xml2::xml_attr(refs, "KeySequence")))
    paste(item_names[xml2::xml_attr(refs, "ItemOID")[order]], collapse = ", ")
  }, character(1))
  comments <- xml2::xml_find_all(doc, "//*[local-name()='CommentDef']")
  comment_text <- stats::setNames(
    trimws(gsub("[[:space:]]+", " ", xml2::xml_text(comments))),
    xml2::xml_attr(comments, "OID")
  )
  comment <- unname(comment_text[xml2::xml_attr(groups, "CommentOID")])

  list(
    protocol = xml2::xml_text(xml2::xml_find_first(doc, "//GlobalVariables/ProtocolName")),
    define_version = xml2::xml_attr(mdv, "DefineVersion"),
    standard_name = xml2::xml_attr(mdv, "StandardName"),
    standard_version = xml2::xml_attr(mdv, "StandardVersion"),
    # Define-XML 2.1 lists every standard, including controlled terminology
    standards = data.frame(
      name = xml2::xml_attr(standards, "Name"),
      type = xml2::xml_attr(standards, "Type"),
      publishing_set = xml2::xml_attr(standards, "PublishingSet"),
      version = xml2::xml_attr(standards, "Version"),
      stringsAsFactors = FALSE
    ),
    dictionaries = unique(data.frame(
      dictionary = xml2::xml_attr(dictionaries, "Dictionary"),
      version = xml2::xml_attr(dictionaries, "Version"),
      stringsAsFactors = FALSE
    )),
    datasets = data.frame(
      name = xml2::xml_attr(groups, "Name"),
      label = trimws(xml2::xml_text(xml2::xml_find_first(groups, "./Description/TranslatedText"))),
      class = define_class(groups),
      purpose = xml2::xml_attr(groups, "Purpose"),
      keys = keys,
      comment = ifelse(is.na(comment), "", comment),
      structure = xml2::xml_attr(groups, "Structure"),
      stringsAsFactors = FALSE
    )
  )
}

# The dataset class is an attribute in Define-XML 2.0 and an element in 2.1.
define_class <- function(groups) {
  class <- xml2::xml_attr(groups, "Class")
  element <- xml2::xml_attr(xml2::xml_find_first(groups, "./*[local-name()='Class']"), "Name")
  ifelse(is.na(class), element, class)
}

# The analysis datasets of a define.xml. One that also describes tabulation
# datasets marks each dataset with its purpose.
analysis_datasets <- function(datasets) {
  analysis <- datasets$purpose %in% "Analysis"
  if (any(analysis)) datasets[analysis, , drop = FALSE] else datasets
}

# The variables of the analysis datasets of a define.xml.
analysis_variables <- function(define) {
  variables <- extract_variable_info_from_define(define)
  keep <- analysis_datasets(read_define(define)$datasets)$name
  variables[variables$Dataset %in% keep, , drop = FALSE]
}

join_versions <- function(x) {
  x <- x[!is.na(x) & nzchar(x)]
  paste(x[!duplicated(toupper(x))], collapse = "; ")
}

#' Study data standards and dictionaries (ADRG Section 1.3)
#'
#' Builds the Study Data Standards and Dictionary Inventory table of the ADRG
#' from the define.xml files of the analysis and tabulation data.
#'
#' One define.xml that describes both the tabulation and the analysis datasets
#' can be given as `define` alone.
#'
#' The standard and its version, the Define-XML version and the dictionaries
#' (MedDRA, WHODrug) are read from the define.xml files. Controlled terminology
#' versions are read when the define.xml lists them, which Define-XML 2.1 does
#' and 2.0 does not.
#'
#' `standards` fills or replaces any row. It is a list with any of `sdtm`,
#' `sdtm_ct`, `adam`, `adam_ct`, `define`, `taug`, `medications`,
#' `medical_events` and `other`. For the medical events dictionary, give
#' `"Initial: ...\n\nFinal: ..."` to show the two versions on separate lines.
#'
#' @param define Path to the define.xml of the analysis (ADaM) data.
#' @param sdtm_define Path to the define.xml of the tabulation (SDTM) data.
#' @param standards List of values that are not in the define.xml files; see
#'   above.
#'
#' @return A data frame with the columns `Standard or Dictionary` and
#'   `Versions Used`, with the rows of the template table. With no inputs the
#'   values are empty, as in the blank template.
#' @export
adrg_standards <- function(define = NULL, sdtm_define = NULL, standards = list()) {
  rows <- c(
    sdtm = "SDTM", sdtm_ct = "SDTM Controlled Terminology", adam = "ADaM",
    adam_ct = "ADaM Controlled Terminology", define = "Data Definitions",
    taug = "TAUG (if applicable)", medications = "Medications Dictionary",
    medical_events = "Medical Events Dictionary", other = "Other standards (optional)"
  )
  values <- stats::setNames(rep("", length(rows)), names(rows))
  blank <- is.null(define) && is.null(sdtm_define) && !length(standards)
  if (blank) {
    values[["medical_events"]] <- "Initial:\n\nFinal:"
  }

  adam <- if (is.null(define)) NULL else read_define(define)
  sdtm <- if (is.null(sdtm_define)) NULL else read_define(sdtm_define)
  # Define-XML 2.0 names one standard for the file; 2.1 lists them all.
  listed <- rbind(adam$standards, sdtm$standards)
  standard <- function(meta, set) {
    if (!is.null(meta) && !is.na(meta$standard_name)) {
      return(join_versions(paste(meta$standard_name, meta$standard_version)))
    }
    ig <- listed[listed$type %in% "IG", , drop = FALSE]
    matches <- ifelse(
      !is.na(ig$publishing_set) & nzchar(ig$publishing_set),
      ig$publishing_set %in% set,
      grepl(paste0("^", set, "($|IG\\b|[^A-Za-z])"), ig$name, ignore.case = TRUE)
    )
    s <- ig[matches, , drop = FALSE]
    join_versions(paste(s$name, s$version))
  }
  terminology <- function(set) {
    s <- listed[listed$type %in% "CT" & listed$publishing_set %in% set, , drop = FALSE]
    join_versions(paste(s$name, s$version))
  }
  dictionary <- function(pattern) {
    d <- rbind(adam$dictionaries, sdtm$dictionaries)
    d <- d[grepl(pattern, d$dictionary, ignore.case = TRUE), , drop = FALSE]
    join_versions(paste(d$dictionary, d$version))
  }

  if (!is.null(adam) || !is.null(sdtm)) {
    values[["sdtm"]] <- standard(sdtm, "SDTM")
    values[["sdtm_ct"]] <- terminology("SDTM")
    values[["adam"]] <- standard(adam, "ADaM")
    values[["adam_ct"]] <- terminology("ADaM")
    values[["define"]] <- paste("Define-XML", (adam %||% sdtm)$define_version)
  }
  if (!is.null(adam) || !is.null(sdtm)) {
    values[["medications"]] <- dictionary("who")
    values[["medical_events"]] <- dictionary("meddra")
  }
  for (key in intersect(names(standards), names(rows))) {
    values[[key]] <- paste(unlist(standards[[key]]), collapse = "; ")
  }

  data.frame(
    `Standard or Dictionary` = unname(rows),
    `Versions Used` = unname(values),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Core variables (ADRG Section 3.2)
#'
#' Builds the Core Variables table of the ADRG: the ADSL variables that are
#' represented across most analysis datasets, with their labels.
#'
#' A variable is listed when it is in ADSL and in more than `min_share` of the
#' other analysis datasets. The variables and labels are read from the
#' define.xml with [extract_variable_info_from_define()] and
#' [extract_common_adsl_variables()].
#'
#' @param define Path to the define.xml of the analysis (ADaM) data. `NULL`
#'   gives the rows of the blank template.
#' @param min_share Share of the other analysis datasets a variable must
#'   exceed to be listed. The default lists variables that are in more than
#'   half of them.
#'
#' @return A data frame with the columns `Variable Name` and
#'   `Variable Description`, in the order of the variables in ADSL.
#' @export
adrg_core_variables <- function(define = NULL, min_share = 0.5) {
  if (is.null(define)) {
    return(data.frame(
      `Variable Name` = c("STUDYID", "USUBJID", "ESTzz\\*FL", ""),
      `Variable Description` = c(
        "Study identifier used for this protocol", "Unique subject identifier",
        "Estimand zz Population Flag", ""
      ),
      check.names = FALSE,
      stringsAsFactors = FALSE
    ))
  }

  variables <- analysis_variables(define)
  others <- setdiff(unique(variables$Dataset), "ADSL")
  common <- extract_common_adsl_variables(
    variables,
    min_domains_count = floor(length(others) * min_share) + 1
  )
  adsl <- variables[variables$Dataset == "ADSL", , drop = FALSE]
  adsl <- adsl[adsl$Name %in% common$Variable, , drop = FALSE]

  data.frame(
    `Variable Name` = adsl$Name,
    `Variable Description` = adsl$Description,
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

#' Analysis dataset inventory (ADRG Section 5.2)
#'
#' Builds the Analysis Datasets table of the ADRG. The datasets, their labels
#' and their classes are read from the define.xml. What each dataset is used
#' for is not recorded there and is supplied through `datasets`.
#'
#' `datasets` is a named list with one entry per dataset, each a list with any
#' of:
#'
#' * `purpose`: `"E"`, `"S"` or `"I"` (efficacy, safety, immunogenicity), or a
#'   combination such as `"E/S"`.
#' * `baseline`, `other`, `primary`: `true` to mark the column with an X.
#'
#' ADSL is marked as baseline or other participant characteristics unless
#' `datasets` says otherwise.
#'
#' Each dataset name links to the section that describes it. Give that section
#' the identifier `sec-` followed by the dataset name in lower case, for example
#' `### ADSL - Subject-Level Analysis Dataset {#sec-adsl}`. A dataset whose
#' section is not yet in the document is listed without a link, and
#' [adrg_status()] reports the sections that are missing.
#'
#' @param define Path to the define.xml of the analysis (ADaM) data. `NULL`
#'   gives the rows of the blank template.
#' @param datasets Named list of details per dataset; see above.
#' @param sections Identifiers of the sections in the document, used to decide
#'   which datasets to link. `NULL` reads them from the document being
#'   rendered; outside a render every dataset is linked.
#'
#' @return A data frame with the columns of the template table.
#' @export
adrg_datasets <- function(define = NULL, datasets = list(), sections = NULL) {
  if (is.null(define)) {
    meta <- data.frame(
      name = c("ADSL", "ADICE", ""),
      label = c("Subject Level Analysis Dataset", "Intercurrent Events Analysis Dataset", ""),
      class = c("ADSL", "OCCDS", ""),
      stringsAsFactors = FALSE
    )
    datasets <- list(
      ADSL = list(baseline = TRUE, primary = TRUE),
      ADICE = list(purpose = "E/S", primary = TRUE)
    )
  } else {
    meta <- analysis_datasets(read_define(define)$datasets)
    datasets <- utils::modifyList(list(ADSL = list(baseline = TRUE)), datasets)
  }

  class <- dataset_class(meta$class)
  mark <- function(field) {
    vapply(meta$name, function(n) if (isTRUE(datasets[[n]][[field]])) "X" else "", character(1))
  }
  purpose <- vapply(meta$name, function(n) as.character(datasets[[n]]$purpose %||% ""), character(1))
  sections <- sections %||% document_sections()
  # the blank template rows carry no structure, keys or comment
  linked <- is.null(sections) | paste0("sec-", tolower(meta$name)) %in% sections

  data.frame(
    `Dataset - Dataset Label` = ifelse(
      nzchar(meta$name),
      ifelse(
        linked,
        sprintf("[%s](#sec-%s) - %s", meta$name, tolower(meta$name), meta$label),
        sprintf("%s - %s", meta$name, meta$label)
      ),
      ""
    ),
    Class = unname(class),
    `Efficacy (E) / Safety (S) / Immunogenicity (I)` = unname(purpose),
    `Baseline or other participant characteristics` = unname(mark("baseline")),
    Other = unname(mark("other")),
    `Primary Objective` = unname(mark("primary")),
    check.names = FALSE,
    stringsAsFactors = FALSE
  )
}

# The class of a dataset as the ADRG writes it: ADSL, BDS or OCCDS.
dataset_class <- function(class) {
  classes <- c(
    "SUBJECT LEVEL ANALYSIS DATASET" = "ADSL",
    "BASIC DATA STRUCTURE" = "BDS",
    "OCCURRENCE DATA STRUCTURE" = "OCCDS"
  )
  unname(ifelse(class %in% names(classes), classes[class], class))
}

# Identifiers of the sections of a document, such as "sec-adsl".
section_ids <- function(lines) {
  found <- regmatches(lines, gregexpr("\\{#[A-Za-z0-9_-]+", lines))
  sub("^\\{#", "", unlist(found))
}

# The section identifiers of the document being rendered, or NULL outside a
# render.
document_sections <- function(input = knitr::current_input(dir = TRUE)) {
  if (is.null(input) || !file.exists(input)) {
    return(NULL)
  }
  lines <- read_qmd(input)
  # adrg_dataset_sections() writes a section for every dataset
  if (sections_generated(lines)) {
    return(NULL)
  }
  section_ids(lines)
}

# Whether the document writes its dataset sections with adrg_dataset_sections().
sections_generated <- function(lines) {
  any(grepl("adrg_dataset_sections(", lines, fixed = TRUE))
}
