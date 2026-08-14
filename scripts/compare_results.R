arguments <- commandArgs(trailingOnly = TRUE)
value_for <- function(name, default = NULL) {
  hit <- arguments[grepl(paste0("^", name, "="), arguments)]
  if (length(hit) == 0L) return(default)
  sub(paste0("^", name, "="), "", hit[[length(hit)]])
}

reference_root <- value_for("--reference")
candidate_root <- value_for("--candidate")
tolerance <- as.numeric(value_for("--tolerance", "1e-8"))
report_path <- value_for(
  "--report",
  if (is.null(candidate_root)) NULL else file.path(candidate_root, "comparison_report.csv")
)
if (is.null(reference_root) || is.null(candidate_root) || is.null(report_path)) {
  stop(
    "Usage: Rscript scripts/compare_results.R ",
    "--reference=<validated-results> --candidate=<new-results> ",
    "[--tolerance=1e-8] [--report=<path>]",
    call. = FALSE
  )
}
reference_root <- normalizePath(reference_root, winslash = "/", mustWork = TRUE)
candidate_root <- normalizePath(candidate_root, winslash = "/", mustWork = TRUE)

relative_files <- function(root) {
  aim_roots <- file.path(root, paste0("Aim", 1:3))
  aim_roots <- aim_roots[dir.exists(aim_roots)]
  files <- unlist(lapply(aim_roots, function(path) {
    list.files(
      path,
      pattern = "\\.csv$",
      recursive = TRUE,
      full.names = TRUE
    )
  }), use.names = FALSE)
  files <- files[!grepl(
    "figure_manifest|workbook_manifest",
    basename(files),
    ignore.case = TRUE
  )]
  files <- files[!grepl(
    "[/\\\\]review_summary[/\\\\]",
    files,
    ignore.case = TRUE
  )]
  normalized <- vapply(files, function(path) {
    normalizePath(path, winslash = "/", mustWork = TRUE)
  }, character(1))
  substr(normalized, nchar(root) + 2L, nchar(normalized))
}

reference_files <- sort(unique(relative_files(reference_root)))
candidate_files <- sort(unique(relative_files(candidate_root)))
all_files <- sort(union(reference_files, candidate_files))
if (length(all_files) == 0L) {
  stop("No Aim-level CSV files were found in either result directory.", call. = FALSE)
}

compare_column <- function(reference, candidate, tolerance) {
  if (is.numeric(reference) && is.numeric(candidate)) {
    same_na <- identical(is.na(reference), is.na(candidate))
    finite <- is.finite(reference) & is.finite(candidate)
    maximum_difference <- if (any(finite)) {
      max(abs(reference[finite] - candidate[finite]))
    } else {
      0
    }
    return(list(
      equal = same_na && maximum_difference <= tolerance,
      maximum_difference = maximum_difference
    ))
  }
  list(
    equal = identical(as.character(reference), as.character(candidate)),
    maximum_difference = NA_real_
  )
}

records <- lapply(all_files, function(relative) {
  reference_path <- file.path(reference_root, relative)
  candidate_path <- file.path(candidate_root, relative)
  if (!file.exists(reference_path) || !file.exists(candidate_path)) {
    return(tibble::tibble(
      path = relative,
      status = "missing_file",
      detail = ifelse(
        file.exists(reference_path),
        "missing_from_candidate",
        "missing_from_reference"
      ),
      maximum_numeric_difference = NA_real_
    ))
  }
  reference <- readr::read_csv(
    reference_path,
    show_col_types = FALSE,
    progress = FALSE
  )
  candidate <- readr::read_csv(
    candidate_path,
    show_col_types = FALSE,
    progress = FALSE
  )
  if (!identical(names(reference), names(candidate))) {
    return(tibble::tibble(
      path = relative,
      status = "different_columns",
      detail = "Column names or order differ",
      maximum_numeric_difference = NA_real_
    ))
  }
  if (nrow(reference) != nrow(candidate)) {
    return(tibble::tibble(
      path = relative,
      status = "different_rows",
      detail = paste0(nrow(reference), " versus ", nrow(candidate)),
      maximum_numeric_difference = NA_real_
    ))
  }
  comparisons <- Map(
    compare_column,
    reference,
    candidate,
    MoreArgs = list(tolerance = tolerance)
  )
  equal <- vapply(comparisons, `[[`, logical(1), "equal")
  differences <- vapply(
    comparisons,
    `[[`,
    numeric(1),
    "maximum_difference"
  )
  tibble::tibble(
    path = relative,
    status = ifelse(all(equal), "match", "different_values"),
    detail = paste(names(reference)[!equal], collapse = ";"),
    maximum_numeric_difference = ifelse(
      any(is.finite(differences)),
      max(differences, na.rm = TRUE),
      NA_real_
    )
  )
})

report <- dplyr::bind_rows(records)
readr::write_csv(report, report_path, na = "")
if (any(report$status != "match")) {
  print(dplyr::filter(report, .data$status != "match"), n = Inf)
  stop("Result comparison found differences. See: ", report_path, call. = FALSE)
}
message(
  "All ", nrow(report),
  " canonical analysis CSV files match within tolerance ", tolerance, "."
)
message("Comparison report: ", normalizePath(report_path, winslash = "/"))
