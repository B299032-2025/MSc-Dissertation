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
setwd(project_root)

required_packages <- c(
  "dplyr",
  "tidyr",
  "readr",
  "purrr",
  "stringr",
  "tibble",
  "ggplot2",
  "vegan",
  "scales",
  "jsonlite",
  "digest",
  "openxlsx",
  "ANCOMBC",
  "phyloseq"
)
missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]
if (length(missing_packages) > 0L) {
  stop(
    "Missing R packages: ",
    paste(missing_packages, collapse = ", "),
    call. = FALSE
  )
}

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
  library(stringr)
  library(tibble)
  library(ggplot2)
})

source(file.path(project_root, "R", "config.R"))
source(file.path(project_root, "R", "functions_data.R"))
source(file.path(project_root, "R", "functions_analysis.R"))

parse_cli <- function(args) {
  values <- list(
    aim = "all",
    analysis = "",
    skip_robustness = FALSE,
    warn_immediate = FALSE,
    input_root = ".",
    output_dir = "results/dissertation-run",
    build_workbooks = TRUE,
    cross_aim = "auto"
  )
  for (arg in args) {
    if (grepl("^--aim=", arg)) {
      values$aim <- sub("^--aim=", "", arg)
    } else if (grepl("^--analysis=", arg)) {
      values$analysis <- sub("^--analysis=", "", arg)
    } else if (grepl("^--skip-robustness=", arg)) {
      values$skip_robustness <- tolower(
        sub("^--skip-robustness=", "", arg)
      ) %in% c("true", "yes", "1")
    } else if (grepl("^--warn-immediate=", arg)) {
      values$warn_immediate <- tolower(
        sub("^--warn-immediate=", "", arg)
      ) %in% c("true", "yes", "1")
    } else if (grepl("^--output-dir=", arg)) {
      values$output_dir <- sub("^--output-dir=", "", arg)
    } else if (grepl("^--input-root=", arg)) {
      values$input_root <- sub("^--input-root=", "", arg)
    } else if (grepl("^--build-workbooks=", arg)) {
      values$build_workbooks <- tolower(
        sub("^--build-workbooks=", "", arg)
      ) %in% c("true", "yes", "1")
    } else if (grepl("^--cross-aim=", arg)) {
      cross_aim <- tolower(sub("^--cross-aim=", "", arg))
      if (!cross_aim %in% c("auto", "true", "false")) {
        pipeline_stop(
          "--cross-aim must be auto, true, or false."
        )
      }
      values$cross_aim <- cross_aim
    }
  }
  values
}

cli <- parse_cli(commandArgs(trailingOnly = TRUE))
if (isTRUE(cli$warn_immediate)) options(warn = 1)
input_root_path <- if (grepl("^[A-Za-z]:[/\\\\]|^/", cli$input_root)) {
  cli$input_root
} else {
  file.path(project_root, cli$input_root)
}
input_root <- normalizePath(
  input_root_path,
  winslash = "/",
  mustWork = TRUE
)
analysis_names <- names(project_config$analyses)
if (nzchar(cli$analysis)) {
  if (!cli$analysis %in% analysis_names) {
    pipeline_stop("Unknown analysis: ", cli$analysis)
  }
  selected_analyses <- cli$analysis
} else if (!identical(cli$aim, "all")) {
  selected_analyses <- analysis_names[
    vapply(
      project_config$analyses,
      function(definition) {
        as.character(definition$aim_id) == cli$aim
      },
      logical(1)
    )
  ]
} else {
  selected_analyses <- analysis_names
}
if (length(selected_analyses) == 0L) {
  pipeline_stop("No analyses selected.")
}
cross_aim_requirements <- c(
  "aim1_primary",
  "aim1_broader",
  "aim2_primary",
  "aim2_broader",
  "aim3_primary",
  "aim3_broader"
)
run_cross_aim <- if (identical(cli$cross_aim, "auto")) {
  all(cross_aim_requirements %in% selected_analyses)
} else {
  identical(cli$cross_aim, "true")
}
if (run_cross_aim &&
    !all(cross_aim_requirements %in% selected_analyses)) {
  pipeline_stop(
    "Cross-Aim integration must use results from the same run. ",
    "Run --aim=all or set --cross-aim=false."
  )
}

message(
  "Dissertation analysis: loading source sets for ",
  paste(selected_analyses, collapse = ", ")
)
main_required_source_sets <- unique(unlist(lapply(
  project_config$analyses[selected_analyses],
  function(definition) {
    c(definition$group_1_sets, definition$group_2_sets)
  }
)))
required_source_sets <- main_required_source_sets
borderline_qc <- project_config$borderline_read_qc
borderline_replacements <- borderline_qc$source_replacements
affected_main_sets <- intersect(
  main_required_source_sets,
  names(borderline_replacements)
)
required_source_sets <- unique(c(
  required_source_sets,
  unname(borderline_replacements[affected_main_sets])
))
unknown_source_sets <- setdiff(
  required_source_sets,
  names(project_config$source_sets)
)
if (length(unknown_source_sets) > 0L) {
  pipeline_stop(
    "Unknown required source set(s): ",
    paste(unknown_source_sets, collapse = ", ")
  )
}
source_data <- list()
for (set_name in required_source_sets) {
  message("  reading source set: ", set_name)
  source_data[[set_name]] <- load_source_set(
    set_name,
    project_config$source_sets[[set_name]],
    input_root
  )
}

output_path <- if (grepl("^[A-Za-z]:[/\\\\]|^/", cli$output_dir)) {
  cli$output_dir
} else {
  file.path(project_root, cli$output_dir)
}
output_path <- normalizePath(
  output_path,
  winslash = "/",
  mustWork = FALSE
)
if (dir.exists(output_path) &&
    length(list.files(output_path, all.files = TRUE, no.. = TRUE)) > 0L) {
  pipeline_stop(
    "Output directory is not empty: ",
    output_path,
    ". Use a new --output-dir to prevent stale or mixed results."
  )
}
output_root <- make_dir(output_path)
input_audit <- dplyr::bind_rows(lapply(
  source_data,
  `[[`,
  "input_paths"
)) |>
  audit_paths(root = input_root)
write_csv_safe(
  input_audit,
  file.path(output_root, "input_file_audit.csv")
)

robustness_decision_path <- project_path(
  project_root,
  project_config$robustness_decision_file
)
robustness_decisions <- read_csv_input(
  robustness_decision_path
) |>
  dplyr::mutate(
    aim_id = as.integer(.data$aim_id)
  )

code_audit <- audit_paths(
  tibble::tibble(
    component = c(
      "configuration",
      "data_functions",
      "analysis_functions",
      "entry_point",
      "robustness_decisions"
    ),
    path = c(
      file.path(project_root, "R", "config.R"),
      file.path(project_root, "R", "functions_data.R"),
      file.path(project_root, "R", "functions_analysis.R"),
      file.path(project_root, "R", "run_project.R"),
      robustness_decision_path
    )
  ),
  root = project_root
)
write_csv_safe(
  code_audit,
  file.path(output_root, "code_file_audit.csv")
)
package_audit <- tibble::tibble(
  package = required_packages,
  version = vapply(required_packages, function(package) {
    as.character(utils::packageVersion(package))
  }, character(1))
)
write_csv_safe(
  package_audit,
  file.path(output_root, "package_versions.csv")
)
run_parameters <- tibble::tibble(
  parameter = c(
    "analysis_id",
    "aim",
    "analysis",
    "skip_robustness",
    "build_workbooks",
    "cross_aim",
    "input_root",
    "output_dir",
    "r_version",
    "platform",
    "locale_ctype",
    "time_zone"
  ),
  value = c(
    project_config$analysis_id,
    cli$aim,
    cli$analysis,
    as.character(cli$skip_robustness),
    as.character(cli$build_workbooks),
    as.character(run_cross_aim),
    path_for_manifest(input_root, root = project_root),
    path_for_manifest(output_root, root = project_root),
    R.version.string,
    R.version$platform,
    Sys.getlocale("LC_CTYPE"),
    Sys.timezone()
  )
)
write_csv_safe(
  run_parameters,
  file.path(output_root, "run_parameters.csv")
)

make_analysis_output_root <- function(definition) {
  make_dir(file.path(
    output_root,
    paste0("Aim", definition$aim_id),
    definition$analysis_role
  ))
}

replace_source_set_names <- function(set_names, replacements) {
  vapply(
    set_names,
    function(set_name) {
      if (set_name %in% names(replacements)) {
        unname(replacements[[set_name]])
      } else {
        set_name
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
}

prepare_borderline_read_qc <- function(
    analysis_id,
    definition,
    stage) {
  qc_branch <- project_config$borderline_read_qc
  variable <- qc_branch$variable
  replacements <- qc_branch$source_replacements
  analysis_source_sets <- unique(c(
    definition$group_1_sets,
    definition$group_2_sets
  ))
  affected_sets <- intersect(
    analysis_source_sets,
    names(replacements)
  )
  stage$metadata2[[variable]] <- NA_character_
  if (length(affected_sets) == 0L) {
    return(list(
      stage = stage,
      context = list(
        definition = qc_branch,
        affected_sets = character(),
        removed_ids = character(),
        stage = NULL
      )
    ))
  }
  for (set_name in affected_sets) {
    replacement_name <- unname(replacements[[set_name]])
    replacement_ids <- source_data[[
      replacement_name
    ]]$metadata2$sample_id
    original_ids <- source_data[[set_name]]$metadata2$sample_id
    unexpected_ids <- setdiff(replacement_ids, original_ids)
    if (length(unexpected_ids) > 0L) {
      pipeline_stop(
        analysis_id,
        " QC replacement ",
        replacement_name,
        " contains sample IDs absent from ",
        set_name,
        ": ",
        paste(unexpected_ids, collapse = ";")
      )
    }
  }
  qc_definition <- definition
  qc_definition$group_1_sets <- replace_source_set_names(
    definition$group_1_sets,
    replacements
  )
  qc_definition$group_2_sets <- replace_source_set_names(
    definition$group_2_sets,
    replacements
  )
  if (!is.null(definition$taxonomy_set_order)) {
    qc_definition$taxonomy_set_order <- replace_source_set_names(
      definition$taxonomy_set_order,
      replacements
    )
  }
  qc_stage <- assemble_analysis_data(
    analysis_id,
    qc_definition,
    source_data,
    project_config
  )
  main_ids <- stage$metadata2$sample_id
  qc_ids <- qc_stage$metadata2$sample_id
  unexpected_ids <- setdiff(qc_ids, main_ids)
  if (length(unexpected_ids) > 0L) {
    pipeline_stop(
      analysis_id,
      " QC branch contains unexpected sample IDs: ",
      paste(unexpected_ids, collapse = ";")
    )
  }
  removed_ids <- setdiff(main_ids, qc_ids)
  stage$metadata2[[variable]] <- ifelse(
    stage$metadata2$sample_id %in% removed_ids,
    "yes",
    "no"
  )
  qc_stage$metadata2[[variable]] <- "no"
  list(
    stage = stage,
    context = list(
      definition = qc_branch,
      affected_sets = affected_sets,
      removed_ids = removed_ids,
      stage = qc_stage
    )
  )
}

run_one_analysis <- function(
    analysis_id,
    definition,
    stage) {
  qc_preparation <- prepare_borderline_read_qc(
    analysis_id,
    definition,
    stage
  )
  stage <- qc_preparation$stage
  borderline_context <- qc_preparation$context
  analysis_root <- make_analysis_output_root(definition)
  all_ids <- stage$metadata2$sample_id
  decision_audit <- build_robustness_decision_audit(
    stage,
    definition,
    robustness_decisions
  )
  main_branch <- make_branch_definition(
    branch_id = "main",
    branch_type = "main",
    covariates = project_config$main_covariates,
    selected_ids = all_ids
  )
  message("  ", analysis_id, ": main")
  main_result <- run_analysis_branch(
    stage,
    definition,
    project_config,
    main_branch,
    file.path(analysis_root, "main"),
    main_result = NULL
  )
  branch_results <- list()
  if (!isTRUE(cli$skip_robustness)) {
    for (variable in project_config$extended_covariates) {
      branch_id <- paste0("add_", safe_token(variable))
      precheck <- if (!variable %in% names(stage$metadata2)) {
        paste0("requested_covariate_missing:", variable)
      } else {
        ""
      }
      branch <- make_branch_definition(
        branch_id = branch_id,
        branch_type = "covariate_adjustment",
        variable = variable,
        covariates = unique(c(
          project_config$main_covariates,
          variable
        )),
        selected_ids = all_ids,
        precheck_reason = precheck
      )
      message("  ", analysis_id, ": ", branch_id)
      branch_results[[branch_id]] <- run_analysis_branch(
        stage,
        definition,
        project_config,
        branch,
        file.path(
          analysis_root,
          "robustness",
          "covariate_adjustment",
          branch_id
        ),
        main_result = main_result
      )
    }
    exclusions <- project_config$exclusion_variables[[
      as.character(definition$aim_id)
    ]]
    for (variable in exclusions) {
      branch_id <- paste0("exclude_", safe_token(variable))
      if (!variable %in% names(stage$metadata2)) {
        message(
          "  ",
          analysis_id,
          ": ",
          branch_id,
          " skipped (variable missing)"
        )
        next
      }
      values <- tolower(clean_text(stage$metadata2[[variable]]))
      exposed_ids <- stage$metadata2$sample_id[
        !is.na(values) & values == "yes"
      ]
      if (length(exposed_ids) == 0L) {
        message(
          "  ",
          analysis_id,
          ": ",
          branch_id,
          " skipped (no marked samples)"
        )
        next
      }
      selected_ids <- setdiff(all_ids, exposed_ids)
      branch <- make_branch_definition(
        branch_id = branch_id,
        branch_type = "exclusion_sensitivity",
        variable = variable,
        covariates = project_config$main_covariates,
        selected_ids = selected_ids,
        selection_reason = paste0(
          "excluded_", variable, "_yes"
        ),
        precheck_reason = ""
      )
      message(
        "  ",
        analysis_id,
        ": ",
        branch_id,
        " (removed ",
        length(exposed_ids),
        ")"
      )
      branch_results[[branch_id]] <- run_analysis_branch(
        stage,
        definition,
        project_config,
        branch,
        file.path(
          analysis_root,
          "robustness",
          "exclusion_sensitivity",
          branch_id
        ),
        main_result = main_result
      )
    }
    qc_branch <- borderline_context$definition
    branch_id <- qc_branch$branch_id
    if (length(borderline_context$affected_sets) == 0L) {
      message(
        "  ",
        analysis_id,
        ": ",
        branch_id,
        " skipped (analysis set unaffected)"
      )
    } else if (length(borderline_context$removed_ids) == 0L) {
      message(
        "  ",
        analysis_id,
        ": ",
        branch_id,
        " skipped (no borderline-read samples)"
      )
    } else {
      qc_stage <- borderline_context$stage
      selected_ids <- qc_stage$metadata2$sample_id
      branch <- make_branch_definition(
        branch_id = branch_id,
        branch_type = qc_branch$branch_type,
        variable = qc_branch$variable,
        covariates = project_config$main_covariates,
        selected_ids = selected_ids,
        selection_reason = qc_branch$selection_reason,
        precheck_reason = ""
      )
      message(
        "  ",
        analysis_id,
        ": ",
        branch_id,
        " (removed ",
        length(borderline_context$removed_ids),
        ")"
      )
      branch_results[[branch_id]] <- run_analysis_branch(
        qc_stage,
        definition,
        project_config,
        branch,
        file.path(
          analysis_root,
          "robustness",
          qc_branch$branch_type,
          branch_id
        ),
        main_result = main_result,
        sample_audit_stage = stage
      )
    }
  }

  summary_dir <- make_dir(file.path(analysis_root, "summary"))
  overview <- dplyr::bind_rows(
    main_result$run_summary,
    dplyr::bind_rows(lapply(
      branch_results,
      `[[`,
      "run_summary"
    ))
  )
  comparison <- dplyr::bind_rows(lapply(
    names(branch_results),
    function(branch_id) {
      branch_results[[branch_id]]$comparison |>
        dplyr::mutate(
          branch_id = branch_id,
          .before = 1
        )
    }
  ))
  write_csv_safe(
    overview,
    file.path(summary_dir, "00_branch_overview.csv")
  )
  write_csv_safe(
    comparison,
    file.path(summary_dir, "01_robustness_comparison.csv")
  )
  write_csv_safe(
    combine_model_results(
      main_result$report_results,
      main_result$alpha_results,
      main_result$beta
    ),
    file.path(summary_dir, "02_main_model_results.csv")
  )
  write_csv_safe(
    main_result$da$results,
    file.path(summary_dir, "03_main_da_results.csv")
  )
  is_aim_1_or_2 <-
    definition$aim_id %in% c(1L, 2L)
  report_registry_file <- if (is_aim_1_or_2) {
    "05_report_metric_registry.csv"
  } else {
    "04_report_metric_registry.csv"
  }
  sample_registry_file <- if (is_aim_1_or_2) {
    "06_analysis_sample_registry.csv"
  } else {
    "05_analysis_sample_registry.csv"
  }
  summary_figure_file <- if (is_aim_1_or_2) {
    "07_summary_figure_manifest.csv"
  } else {
    "06_summary_figure_manifest.csv"
  }
  robustness_decision_file <- if (is_aim_1_or_2) {
    "08_robustness_decision_audit.csv"
  } else {
    "07_robustness_decision_audit.csv"
  }
  write_csv_safe(
    stage$report_registry,
    file.path(summary_dir, report_registry_file)
  )
  write_csv_safe(
    stage$sample_audit,
    file.path(summary_dir, sample_registry_file)
  )
  summary_figures <- plot_comparison_scatter(
    comparison,
    paste0(
      definition$aim_label,
      ": robustness branches versus main analysis"
    ),
    file.path(summary_dir, "robustness_vs_main")
  )
  write_csv_safe(
    summary_figures,
    file.path(summary_dir, summary_figure_file)
  )
  write_csv_safe(
    decision_audit,
    file.path(summary_dir, robustness_decision_file)
  )
  summary_sheets <- c(
    "Branch Overview" = "00_branch_overview.csv",
    "Robustness Comparison" =
      "01_robustness_comparison.csv",
    "Main Model Results" = "02_main_model_results.csv",
    "Main DA Results" = "03_main_da_results.csv"
  )
  summary_sheets <- c(
    summary_sheets,
    "Report Registry" = report_registry_file,
    "Sample Registry" = sample_registry_file,
    "Figure Manifest" = summary_figure_file,
    "Robustness Decisions" = robustness_decision_file
  )
  write_workbook_spec(
    summary_dir,
    paste(
      definition$aim_label,
      definition$analysis_role,
      "summary",
      sep = " - "
    ),
    summary_sheets,
    workbook_name = "analysis_summary.xlsx"
  )
  list(
    definition = definition,
    main = main_result,
    branches = branch_results,
    overview = overview,
    comparison = comparison,
    robustness_decision_audit = decision_audit,
    analysis_root = analysis_root
  )
}

all_results <- list()
run_log <- list()
for (analysis_id in selected_analyses) {
  definition <- project_config$analyses[[analysis_id]]
  message(
    "Running ",
    analysis_id,
    " (",
    definition$analysis_role,
    ")"
  )
  started <- Sys.time()
  stage <- assemble_analysis_data(
    analysis_id,
    definition,
    source_data,
    project_config
  )
  result <- tryCatch(
    run_one_analysis(analysis_id, definition, stage),
    error = function(error) error
  )
  finished <- Sys.time()
  if (inherits(result, "error")) {
    run_log[[analysis_id]] <- tibble::tibble(
      analysis_id = analysis_id,
      aim_id = definition$aim_id,
      analysis_role = definition$analysis_role,
      status = "failed",
      message = conditionMessage(result),
      started = as.character(started),
      finished = as.character(finished),
      elapsed_minutes = as.numeric(
        difftime(finished, started, units = "mins")
      )
    )
    write_csv_safe(
      dplyr::bind_rows(run_log),
      file.path(output_root, "run_manifest.csv")
    )
    stop(result)
  }
  all_results[[analysis_id]] <- result
  run_log[[analysis_id]] <- tibble::tibble(
    analysis_id = analysis_id,
    aim_id = definition$aim_id,
    analysis_role = definition$analysis_role,
    status = result$main$run_summary$overall_status[[1]],
    message = "",
    started = as.character(started),
    finished = as.character(finished),
    elapsed_minutes = as.numeric(
      difftime(finished, started, units = "mins")
    )
  )
  write_csv_safe(
    dplyr::bind_rows(run_log),
    file.path(output_root, "run_manifest.csv")
  )
}

scope_pairs <- list(
  c("aim1_primary", "aim1_report_extension"),
  c("aim1_primary", "aim1_broader"),
  c("aim2_primary", "aim2_broader"),
  c("aim3_primary", "aim3_report_extension"),
  c("aim3_primary", "aim3_broader")
)
scope_comparisons <- list()
for (pair in scope_pairs) {
  if (!all(pair %in% names(all_results))) next
  primary_id <- pair[[1]]
  extension_id <- pair[[2]]
  comparison <- compare_branch_to_main(
    all_results[[primary_id]]$main,
    all_results[[extension_id]]$main
  ) |>
    dplyr::mutate(
      primary_analysis_id = primary_id,
      comparison_analysis_id = extension_id,
      .before = 1
    )
  aim_id <- all_results[[primary_id]]$definition$aim_id
  scope_comparisons[[paste(pair, collapse = "_vs_")]] <-
    comparison
  aim_scope_dir <- make_dir(file.path(
    output_root,
    paste0("Aim", aim_id),
    "scope_comparison"
  ))
  current_path <- file.path(
    aim_scope_dir,
    paste0(extension_id, "_vs_", primary_id, ".csv")
  )
  write_csv_safe(comparison, current_path)
}

for (aim_id in 1:3) {
  relevant <- dplyr::bind_rows(lapply(
    scope_comparisons,
    function(comparison) {
      if (nrow(comparison) == 0L) return(NULL)
      primary <- comparison$primary_analysis_id[[1]]
      if (project_config$analyses[[primary]]$aim_id == aim_id) {
        comparison
      } else {
        NULL
      }
    }
  ))
  if (nrow(relevant) == 0L) next
  aim_scope_dir <- make_dir(file.path(
    output_root,
    paste0("Aim", aim_id),
    "scope_comparison"
  ))
  write_csv_safe(
    relevant,
    file.path(aim_scope_dir, "00_scope_comparison.csv")
  )
  figure_manifest <- plot_comparison_scatter(
    relevant |>
      dplyr::mutate(
        branch_id = .data$comparison_analysis_id
      ),
    paste0(
      "Aim ",
      aim_id,
      ": extension/broader scope versus primary"
    ),
    file.path(aim_scope_dir, "scope_vs_primary")
  )
  write_csv_safe(
    figure_manifest,
    file.path(aim_scope_dir, "01_figure_manifest.csv")
  )
  write_workbook_spec(
    aim_scope_dir,
    paste0("Aim ", aim_id, " scope comparison"),
    c(
      "Scope Comparison" = "00_scope_comparison.csv",
      "Figure Manifest" = "01_figure_manifest.csv"
    ),
    workbook_name = "scope_comparison.xlsx"
  )
}

write_aim1_review_summary(
  all_results = all_results,
  scope_comparisons = scope_comparisons,
  output_root = output_root
)

if (run_cross_aim) {
  if (!all(cross_aim_requirements %in% names(all_results))) {
    pipeline_stop(
      "Cross-Aim integration cannot mix results from separate runs. ",
      "All required Aim 1-3 analyses must complete in this run."
    )
  }
  cross_aim <- build_aim3_cross_aim_integration(
      aim1_primary =
        all_results[["aim1_primary"]]$main,
      aim2_primary =
        all_results[["aim2_primary"]]$main,
      aim3_primary =
        all_results[["aim3_primary"]]$main,
      aim1_broader =
        all_results[["aim1_broader"]]$main,
      aim2_broader =
        all_results[["aim2_broader"]]$main,
      aim3_broader =
        all_results[["aim3_broader"]]$main,
      aim1_robustness =
        all_results[["aim1_primary"]]$comparison,
      aim2_robustness =
        all_results[["aim2_primary"]]$comparison,
      aim3_robustness =
        all_results[["aim3_primary"]]$comparison
    )
  integration_dir <- make_dir(file.path(
    output_root,
    "Aim3",
    "cross_aim_integration"
  ))
  write_csv_safe(
    cross_aim$rules,
    file.path(integration_dir, "00_interpretation_rules.csv")
  )
  write_csv_safe(
    cross_aim$summary,
    file.path(integration_dir, "01_classification_summary.csv")
  )
  write_csv_safe(
    cross_aim$matrix,
    file.path(integration_dir, "02_cross_aim_signal_matrix.csv")
  )
  saveRDS(
    cross_aim,
    file.path(
      integration_dir,
      "cross_aim_integration_result.rds"
    )
  )
  write_workbook_spec(
    integration_dir,
    paste(
      "Aim 3 cross-Aim triangulation:",
      "Epilepsy vs Anxiety shared and phenotype-dominant signals"
    ),
    c(
      "Interpretation Rules" =
        "00_interpretation_rules.csv",
      "Classification Summary" =
        "01_classification_summary.csv",
      "Cross-Aim Signal Matrix" =
        "02_cross_aim_signal_matrix.csv"
    ),
    workbook_name = "aim3_cross_aim_integration.xlsx"
  )
}

write_csv_safe(
  dplyr::bind_rows(run_log),
  file.path(output_root, "run_manifest.csv")
)
if (isTRUE(cli$build_workbooks)) {
  workbook_manifest <- build_all_workbooks(output_root)
  write_csv_safe(
    workbook_manifest,
    file.path(output_root, "workbook_manifest.csv")
  )
}
writeLines(
  capture.output(utils::sessionInfo()),
  file.path(output_root, "sessionInfo.txt"),
  useBytes = TRUE
)
saveRDS(
  all_results,
  file.path(output_root, "pipeline_results_index.rds")
)
message("Dissertation R analysis completed.")
