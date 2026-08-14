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

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(tibble)
  library(ggplot2)
})
source(file.path(project_root, "R", "functions_data.R"), encoding = "UTF-8")
source(file.path(project_root, "R", "functions_analysis.R"), encoding = "UTF-8")

tests_run <- 0L
expect_true <- function(value, label) {
  tests_run <<- tests_run + 1L
  if (!isTRUE(value)) stop("Test failed: ", label, call. = FALSE)
}
expect_equal <- function(actual, expected, label, tolerance = 1e-8) {
  tests_run <<- tests_run + 1L
  equal <- isTRUE(all.equal(actual, expected, tolerance = tolerance))
  if (!equal) {
    stop(
      "Test failed: ", label,
      "\nExpected: ", paste(expected, collapse = ", "),
      "\nActual: ", paste(actual, collapse = ", "),
      call. = FALSE
    )
  }
}

expect_equal(clean_text(c(" A ", "", "N/A")), c("A", NA, NA), "clean_text")
expect_equal(safe_numeric(c("1,200", "3.5")), c(1200, 3.5), "safe_numeric")
expect_equal(normalize_sex(c("m", "Female")), c("Male", "Female"), "normalize_sex")
expect_equal(
  normalize_neuter(c("yes", "0", "unknown")),
  c("neutered_or_spayed", "intact", NA),
  "normalize_neuter"
)
expect_equal(
  derive_diet_broad(c("raw food", "dry kibble", "wet and dry")),
  c("Raw", "Dry", "Mixed"),
  "derive_diet_broad"
)

unicode_filename <- intToUtf8(c(0x6587, 0x4EF6, 0x540D, 0x79F0))
unicode_batch <- paste0(intToUtf8(c(0x6240, 0x5728)), "batch")
unicode_manifest <- data.frame(
  "sample.biome9.csv",
  "Batch_1",
  "S1",
  check.names = FALSE,
  stringsAsFactors = FALSE
)
names(unicode_manifest) <- c(unicode_filename, unicode_batch, "sampleID")
expect_equal(
  find_manifest_column(
    unicode_manifest,
    c("\u6587\u4ef6\u540d\u79f0", "file_name"),
    "\u6587\u4ef6|file",
    "taxonomy file name"
  ),
  unicode_filename,
  "Unicode taxonomy header"
)

report <- tibble::tibble(
  sample_id = paste0("S", 1:4),
  source_set = "fixture",
  group_role = rep(c("group_1", "group_2"), each = 2),
  group_label = rep(c("Case", "Control"), each = 2),
  `Invisible Health Score` = c("1", "2", "3", "4"),
  text_field = c("a", "b", "c", "d")
)
classified <- classify_report_metrics(report, "Invisible Health Score", 0.8, 3L)
expect_true(
  classified$registry$model_eligible[
    classified$registry$metric == "Invisible Health Score"
  ],
  "numeric report metric classification"
)
expect_true(
  !classified$registry$model_eligible[
    classified$registry$metric == "text_field"
  ],
  "categorical report metric exclusion"
)

counts <- tibble::tibble(
  sample_id = c("S1", "S2"),
  A = c(3, 0),
  B = c(1, 4)
)
relative <- matrix_to_relative(counts)
expect_equal(rowSums(relative[, -1]), c(1, 1), "relative abundance rows")

model_data <- tibble::tibble(
  sample_id = paste0("M", 1:12),
  group_role = rep(c("group_2", "group_1"), each = 6),
  age_years = rep(c(2, 3, 4), 4),
  sex_normalized = rep(c("Female", "Male"), 6),
  outcome = c(1:6, 11:16)
)
model_result <- fit_group_lm(
  model_data,
  "outcome",
  c("age_years", "sex_normalized"),
  1L,
  "fixture"
)
expect_true(model_result$model_status != "not_estimable", "linear model estimable")
expect_true(model_result$estimate > 0, "group coefficient direction")

workbook_dir <- tempfile("dissertation-workbook-test-")
dir.create(workbook_dir)
on.exit(unlink(workbook_dir, recursive = TRUE, force = TRUE), add = TRUE)
write_csv_safe(tibble::tibble(value = 1:2), file.path(workbook_dir, "data.csv"))
write_workbook_spec(
  workbook_dir,
  "Synthetic workbook test",
  c("Data" = "data.csv"),
  workbook_name = "test.xlsx"
)
workbook_record <- build_workbook_from_spec(
  file.path(workbook_dir, "workbook_spec.json")
)
expect_true(file.exists(file.path(workbook_dir, "test.xlsx")), "workbook generation")
expect_equal(workbook_record$sheet_n, 1L, "workbook sheet count")

message("All ", tests_run, " unit and smoke tests passed.")
