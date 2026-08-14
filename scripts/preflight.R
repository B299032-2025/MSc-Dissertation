script_argument <- commandArgs(trailingOnly = FALSE)
script_file <- sub(
  "^--file=",
  "",
  script_argument[grepl("^--file=", script_argument)]
)
if (length(script_file) != 1L) {
  stop("Run this script with Rscript.", call. = FALSE)
}
project_root <- normalizePath(
  file.path(dirname(script_file), ".."),
  winslash = "/",
  mustWork = TRUE
)

parse_value <- function(prefix, default) {
  arguments <- commandArgs(trailingOnly = TRUE)
  hit <- arguments[grepl(paste0("^", prefix, "="), arguments)]
  if (length(hit) == 0L) return(default)
  sub(paste0("^", prefix, "="), "", hit[[length(hit)]])
}

input_root_value <- parse_value("--input-root", ".")
input_root_path <- if (grepl(
  "^[A-Za-z]:[/\\\\]|^/",
  input_root_value
)) {
  input_root_value
} else {
  file.path(project_root, input_root_value)
}
input_root <- normalizePath(
  input_root_path,
  winslash = "/",
  mustWork = TRUE
)

required_packages <- c(
  "dplyr", "tidyr", "readr", "purrr", "stringr", "tibble",
  "ggplot2", "vegan", "scales", "jsonlite", "digest", "openxlsx",
  "ANCOMBC", "phyloseq"
)
available <- vapply(
  required_packages,
  requireNamespace,
  logical(1),
  quietly = TRUE
)
if (!all(available)) {
  stop(
    "Missing R packages: ",
    paste(required_packages[!available], collapse = ", "),
    call. = FALSE
  )
}

invisible(lapply(
  file.path(
    project_root,
    "R",
    c("config.R", "functions_data.R", "functions_analysis.R", "run_project.R")
  ),
  parse
))
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(tibble)
})
source(file.path(project_root, "R", "config.R"), encoding = "UTF-8")
source(file.path(project_root, "R", "functions_data.R"), encoding = "UTF-8")

checks <- list()
record_check <- function(source_set, input_type, path, status, detail = "") {
  checks[[length(checks) + 1L]] <<- tibble::tibble(
    source_set = source_set,
    input_type = input_type,
    path = path_for_manifest(path, root = input_root),
    status = status,
    detail = detail
  )
}

for (source_set in names(project_config$source_sets)) {
  definition <- project_config$source_sets[[source_set]]
  file_definitions <- list(
    metadata1 = definition$metadata1,
    metadata2 = definition$metadata2,
    taxonomy_manifest = definition$taxonomy_manifest,
    taxonomy_source = if (is.null(definition$taxonomy)) {
      NULL
    } else {
      definition$taxonomy$path
    }
  )
  for (input_type in names(file_definitions)) {
    relative <- file_definitions[[input_type]]
    if (is.null(relative)) next
    path <- project_path(input_root, relative)
    exists <- file.exists(path) || dir.exists(path)
    record_check(
      source_set,
      input_type,
      path,
      ifelse(exists, "ok", "missing")
    )
  }

  metadata1_path <- project_path(input_root, definition$metadata1)
  metadata2_path <- project_path(input_root, definition$metadata2)
  metadata1 <- NULL
  metadata2 <- NULL
  if (file.exists(metadata1_path)) {
    metadata1 <- read_csv_input(metadata1_path, "Sample ID")
  }
  if (file.exists(metadata2_path)) {
    metadata2 <- read_csv_input(metadata2_path, "Serial Number")
  }
  if (!is.null(metadata1) && !is.null(metadata2)) {
    metadata1_ids <- clean_text(metadata1[["Sample ID"]])
    metadata2_ids <- clean_text(metadata2[["Serial Number"]])
    if (anyDuplicated(metadata1_ids) || anyDuplicated(metadata2_ids) ||
        any(is.na(metadata1_ids)) || any(is.na(metadata2_ids))) {
      pipeline_stop("Duplicate or missing sample ID in ", source_set)
    }
    if (!setequal(metadata1_ids, metadata2_ids)) {
      pipeline_stop("metadata1/metadata2 IDs differ in ", source_set)
    }
  }
  if (!is.null(definition$taxonomy)) {
    manifest_path <- project_path(input_root, definition$taxonomy_manifest)
    if (file.exists(manifest_path)) {
      manifest <- read_csv_input(manifest_path, "sampleID")
      file_column <- find_manifest_column(
        manifest,
        c("\u6587\u4ef6\u540d\u79f0", "file_name", "filename"),
        "\u6587\u4ef6|file",
        "taxonomy file name"
      )
      find_manifest_column(
        manifest,
        c("\u6240\u5728batch", "batch"),
        "batch",
        "batch"
      )
      manifest_ids <- clean_text(manifest[["sampleID"]])
      if (!is.null(metadata1) &&
          !setequal(manifest_ids, clean_text(metadata1[["Sample ID"]]))) {
        pipeline_stop("Report/taxonomy IDs differ in ", source_set)
      }
      expected_files <- basename(clean_text(manifest[[file_column]]))
      taxonomy_path <- project_path(input_root, definition$taxonomy$path)
      available_files <- if (identical(definition$taxonomy$type, "zip") &&
          file.exists(taxonomy_path)) {
        basename(utils::unzip(taxonomy_path, list = TRUE)$Name)
      } else if (identical(definition$taxonomy$type, "directory") &&
          dir.exists(taxonomy_path)) {
        basename(list.files(
          taxonomy_path,
          pattern = "\\.biome9\\.csv$",
          recursive = TRUE,
          full.names = TRUE,
          ignore.case = TRUE
        ))
      } else {
        character()
      }
      missing_taxonomy <- setdiff(expected_files, available_files)
      if (length(missing_taxonomy) > 0L) {
        pipeline_stop(
          "Taxonomy files referenced by ", source_set,
          " are missing: ",
          paste(missing_taxonomy, collapse = "; ")
        )
      }
    }
  }
}

decision_path <- project_path(
  project_root,
  project_config$robustness_decision_file
)
record_check(
  "project",
  "robustness_decisions",
  decision_path,
  ifelse(file.exists(decision_path), "ok", "missing")
)

check_table <- dplyr::bind_rows(checks)
print(check_table, n = Inf)
if (any(check_table$status != "ok")) {
  stop("Preflight failed: one or more required inputs are missing.", call. = FALSE)
}
message(
  "Preflight passed: syntax, packages, configuration and input schemas are available."
)
