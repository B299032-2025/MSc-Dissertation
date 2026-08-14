pipeline_theme <- function(base_size = 10) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(face = "bold"),
      plot.subtitle = ggplot2::element_text(colour = "#4B5563"),
      panel.grid.minor = ggplot2::element_blank(),
      legend.position = "bottom",
      axis.title = ggplot2::element_text(face = "bold")
    )
}

save_plot_pair <- function(plot, path_without_extension, width, height) {
  make_dir(dirname(path_without_extension))
  png_path <- paste0(path_without_extension, ".png")
  pdf_path <- paste0(path_without_extension, ".pdf")
  ggplot2::ggsave(
    png_path,
    plot,
    width = width,
    height = height,
    dpi = 300
  )
  ggplot2::ggsave(
    pdf_path,
    plot,
    width = width,
    height = height
  )
  tibble::tibble(
    figure_id = basename(path_without_extension),
    png_path = path_for_manifest(png_path),
    pdf_path = path_for_manifest(pdf_path)
  )
}

direction_from_estimate <- function(estimate) {
  dplyr::case_when(
    is.na(estimate) ~ "not_assessable",
    estimate > 0 ~ "higher_in_group_1",
    estimate < 0 ~ "lower_in_group_1",
    TRUE ~ "no_clear_difference"
  )
}

prepare_model_columns <- function(data, covariates) {
  data$group_role <- factor(
    data$group_role,
    levels = c("group_2", "group_1")
  )
  for (variable in intersect(covariates, names(data))) {
    if (is.character(data[[variable]]) ||
        is.logical(data[[variable]])) {
      data[[variable]] <- droplevels(factor(data[[variable]]))
    }
  }
  data
}

safe_formula <- function(response, covariates) {
  stats::reformulate(
    c("group_role", covariates),
    response = if (is.null(response)) {
      NULL
    } else {
      as.name(response)
    }
  )
}

design_diagnostics <- function(
    data,
    covariates,
    minimum_group_n,
    outcome = NULL) {
  required <- c("sample_id", "group_role", covariates, outcome)
  missing_columns <- setdiff(required, names(data))
  if (length(missing_columns) > 0L) {
    return(list(
      status = "not_estimable",
      reason = paste(
        "missing_columns",
        paste(missing_columns, collapse = ";"),
        sep = ":"
      ),
      warnings = "",
      data = data[0, , drop = FALSE],
      formula = "",
      model_n = 0L,
      group_1_n = 0L,
      group_2_n = 0L,
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    ))
  }
  model_data <- data[, unique(required), drop = FALSE]
  model_data <- model_data[stats::complete.cases(model_data), , drop = FALSE]
  model_data <- prepare_model_columns(model_data, covariates)
  counts <- table(model_data$group_role)
  group_1_n <- if ("group_1" %in% names(counts)) {
    as.integer(counts[["group_1"]])
  } else {
    0L
  }
  group_2_n <- if ("group_2" %in% names(counts)) {
    as.integer(counts[["group_2"]])
  } else {
    0L
  }
  if (group_1_n < minimum_group_n ||
      group_2_n < minimum_group_n) {
    return(list(
      status = "not_estimable",
      reason = paste0(
        "insufficient_complete_cases:group_1=", group_1_n,
        ";group_2=", group_2_n,
        ";minimum=", minimum_group_n
      ),
      warnings = "",
      data = model_data,
      formula = "",
      model_n = nrow(model_data),
      group_1_n = group_1_n,
      group_2_n = group_2_n,
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    ))
  }

  variation_failures <- character()
  warnings <- character()
  for (variable in covariates) {
    values <- model_data[[variable]]
    if (is.numeric(values)) {
      if (length(unique(values)) < 2L ||
          !is.finite(stats::var(values)) ||
          stats::var(values) <= 0) {
        variation_failures <- c(
          variation_failures,
          paste0(variable, "_no_variation")
        )
      }
    } else {
      observed_levels <- levels(droplevels(factor(values)))
      if (length(observed_levels) < 2L) {
        variation_failures <- c(
          variation_failures,
          paste0(variable, "_one_level")
        )
      } else {
        cell_counts <- table(model_data$group_role, values)
        if (any(cell_counts == 0L)) {
          warnings <- c(
            warnings,
            paste0(variable, "_zero_group_category_cell")
          )
        }
        positive_cells <- cell_counts[cell_counts > 0L]
        if (length(positive_cells) > 0L &&
            any(positive_cells < 3L)) {
          warnings <- c(
            warnings,
            paste0(variable, "_sparse_category_cell")
          )
        }
      }
    }
  }
  if (length(variation_failures) > 0L) {
    return(list(
      status = "not_estimable",
      reason = paste(
        unique(variation_failures),
        collapse = ";"
      ),
      warnings = paste(unique(warnings), collapse = ";"),
      data = model_data,
      formula = "",
      model_n = nrow(model_data),
      group_1_n = group_1_n,
      group_2_n = group_2_n,
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    ))
  }

  formula <- safe_formula(
    outcome %||% NULL,
    covariates
  )
  design <- tryCatch(
    stats::model.matrix(
      stats::reformulate(c("group_role", covariates)),
      data = model_data
    ),
    error = function(error) error
  )
  if (inherits(design, "error")) {
    return(list(
      status = "not_estimable",
      reason = paste0(
        "design_matrix_error:",
        conditionMessage(design)
      ),
      warnings = paste(unique(warnings), collapse = ";"),
      data = model_data,
      formula = paste(deparse(formula), collapse = ""),
      model_n = nrow(model_data),
      group_1_n = group_1_n,
      group_2_n = group_2_n,
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    ))
  }
  rank <- qr(design)$rank
  columns <- ncol(design)
  residual_df <- nrow(design) - rank
  if (rank < columns) {
    return(list(
      status = "not_estimable",
      reason = paste0(
        "rank_deficient_design:rank=", rank,
        ";columns=", columns
      ),
      warnings = paste(unique(warnings), collapse = ";"),
      data = model_data,
      formula = paste(deparse(formula), collapse = ""),
      model_n = nrow(model_data),
      group_1_n = group_1_n,
      group_2_n = group_2_n,
      design_rank = rank,
      design_columns = columns,
      residual_df = residual_df
    ))
  }
  if (residual_df <= 0L) {
    return(list(
      status = "not_estimable",
      reason = paste0(
        "no_residual_degrees_of_freedom:",
        residual_df
      ),
      warnings = paste(unique(warnings), collapse = ";"),
      data = model_data,
      formula = paste(deparse(formula), collapse = ""),
      model_n = nrow(model_data),
      group_1_n = group_1_n,
      group_2_n = group_2_n,
      design_rank = rank,
      design_columns = columns,
      residual_df = residual_df
    ))
  }
  if (min(group_1_n, group_2_n) < 3L) {
    warnings <- c(
      warnings,
      "extreme_small_group_fewer_than_3_complete_cases"
    )
  } else if (min(group_1_n, group_2_n) < 6L) {
    warnings <- c(
      warnings,
      "smaller_group_fewer_than_6_complete_cases"
    )
  }
  if (residual_df < 10L) {
    warnings <- c(warnings, "fewer_than_10_residual_df")
  }
  list(
    status = ifelse(
      length(warnings) > 0L,
      "completed_with_warning",
      "completed"
    ),
    reason = "",
    warnings = paste(unique(warnings), collapse = ";"),
    data = model_data,
    formula = paste(deparse(formula), collapse = ""),
    model_n = nrow(model_data),
    group_1_n = group_1_n,
    group_2_n = group_2_n,
    design_rank = rank,
    design_columns = columns,
    residual_df = residual_df
  )
}

empty_model_result <- function(
    feature_id,
    result_type,
    diagnostics,
    message = diagnostics$reason) {
  tibble::tibble(
    result_type = result_type,
    feature_id = feature_id,
    estimate = NA_real_,
    std_error = NA_real_,
    statistic = NA_real_,
    p_value = NA_real_,
    q_value = NA_real_,
    conf_low = NA_real_,
    conf_high = NA_real_,
    group_1_mean = NA_real_,
    group_2_mean = NA_real_,
    model_n = diagnostics$model_n,
    group_1_n = diagnostics$group_1_n,
    group_2_n = diagnostics$group_2_n,
    formula = diagnostics$formula,
    model_status = "not_estimable",
    model_message = message,
    model_warnings = diagnostics$warnings,
    adjusted_r_squared = NA_real_,
    residual_sigma = NA_real_,
    max_cooks_distance = NA_real_,
    direction = "not_assessable"
  )
}

fit_group_lm <- function(
    data,
    outcome,
    covariates,
    minimum_group_n,
    result_type) {
  diagnostics <- design_diagnostics(
    data,
    covariates,
    minimum_group_n,
    outcome
  )
  if (identical(diagnostics$status, "not_estimable")) {
    return(empty_model_result(
      outcome,
      result_type,
      diagnostics
    ))
  }
  formula <- safe_formula(outcome, covariates)
  fit <- tryCatch(
    stats::lm(formula, data = diagnostics$data),
    error = function(error) error
  )
  if (inherits(fit, "error")) {
    return(empty_model_result(
      outcome,
      result_type,
      diagnostics,
      paste0("lm_error:", conditionMessage(fit))
    ))
  }
  coefficient_name <- grep(
    "^group_rolegroup_1$",
    rownames(summary(fit)$coefficients),
    value = TRUE
  )
  if (length(coefficient_name) != 1L) {
    return(empty_model_result(
      outcome,
      result_type,
      diagnostics,
      "group_1_coefficient_not_estimable"
    ))
  }
  coefficient_name <- coefficient_name[[1]]
  coefficient <- summary(fit)$coefficients[coefficient_name, ]
  interval <- tryCatch(
    stats::confint(fit, coefficient_name, level = 0.95),
    error = function(error) c(NA_real_, NA_real_)
  )
  group_means <- diagnostics$data |>
    dplyr::group_by(.data$group_role) |>
    dplyr::summarise(
      mean = mean(.data[[outcome]], na.rm = TRUE),
      .groups = "drop"
    )
  mean_for <- function(group) {
    value <- group_means$mean[group_means$group_role == group]
    ifelse(length(value) == 1L, value[[1]], NA_real_)
  }
  tibble::tibble(
    result_type = result_type,
    feature_id = outcome,
    estimate = unname(coefficient[["Estimate"]]),
    std_error = unname(coefficient[["Std. Error"]]),
    statistic = unname(coefficient[["t value"]]),
    p_value = unname(coefficient[["Pr(>|t|)"]]),
    q_value = NA_real_,
    conf_low = unname(interval[[1]]),
    conf_high = unname(interval[[2]]),
    group_1_mean = mean_for("group_1"),
    group_2_mean = mean_for("group_2"),
    model_n = stats::nobs(fit),
    group_1_n = diagnostics$group_1_n,
    group_2_n = diagnostics$group_2_n,
    formula = paste(deparse(formula), collapse = ""),
    model_status = diagnostics$status,
    model_message = "",
    model_warnings = diagnostics$warnings,
    adjusted_r_squared = summary(fit)$adj.r.squared,
    residual_sigma = summary(fit)$sigma,
    max_cooks_distance = suppressWarnings(
      max(stats::cooks.distance(fit), na.rm = TRUE)
    ),
    direction = direction_from_estimate(
      unname(coefficient[["Estimate"]])
    )
  )
}

run_numeric_model_set <- function(
    data,
    outcomes,
    covariates,
    minimum_group_n,
    result_type) {
  outcomes <- intersect(outcomes, names(data))
  if (length(outcomes) == 0L) return(tibble::tibble())
  results <- dplyr::bind_rows(lapply(outcomes, function(outcome) {
    fit_group_lm(
      data,
      outcome,
      covariates,
      minimum_group_n,
      result_type
    )
  }))
  completed <- which(
    results$model_status %in% c(
      "completed",
      "completed_with_warning"
    ) &
      is.finite(results$p_value)
  )
  results$q_value <- NA_real_
  results$q_value[completed] <- stats::p.adjust(
    results$p_value[completed],
    method = "BH"
  )
  results
}

calculate_alpha_metrics <- function(stage, sample_ids) {
  relative <- stage$taxonomy_relative$genus |>
    dplyr::filter(.data$sample_id %in% sample_ids)
  counts <- stage$taxonomy_counts$genus |>
    dplyr::filter(.data$sample_id %in% sample_ids) |>
    dplyr::slice(match(relative$sample_id, .data$sample_id))
  rel_matrix <- as.matrix(relative[, -1, drop = FALSE])
  count_matrix <- as.matrix(counts[, -1, drop = FALSE])
  tibble::tibble(
    sample_id = relative$sample_id,
    observed_taxa = rowSums(count_matrix > 0, na.rm = TRUE),
    shannon = apply(rel_matrix, 1L, function(values) {
      values <- values[is.finite(values) & values > 0]
      -sum(values * log(values))
    }),
    simpson = apply(rel_matrix, 1L, function(values) {
      values <- values[is.finite(values) & values > 0]
      1 - sum(values^2)
    })
  ) |>
    dplyr::left_join(stage$metadata2, by = "sample_id")
}

run_report_models <- function(
    stage,
    sample_ids,
    covariates,
    minimum_group_n) {
  model_data <- stage$metadata2 |>
    dplyr::filter(.data$sample_id %in% sample_ids) |>
    dplyr::left_join(
      stage$report_matrix |>
        dplyr::select(
          -"source_set",
          -"group_role",
          -"group_label"
        ),
      by = "sample_id"
    )
  metrics <- stage$report_registry$metric[
    stage$report_registry$model_eligible
  ]
  run_numeric_model_set(
    model_data,
    metrics,
    covariates,
    minimum_group_n,
    "report_metric"
  )
}

run_alpha_models <- function(
    stage,
    sample_ids,
    covariates,
    minimum_group_n) {
  alpha <- calculate_alpha_metrics(stage, sample_ids)
  list(
    data = alpha,
    results = run_numeric_model_set(
      alpha,
      c("observed_taxa", "shannon", "simpson"),
      covariates,
      minimum_group_n,
      "alpha_diversity"
    )
  )
}

run_beta_analysis <- function(
    stage,
    sample_ids,
    covariates,
    minimum_group_n,
    permutations,
    seed) {
  relative <- stage$taxonomy_relative$genus |>
    dplyr::filter(.data$sample_id %in% sample_ids)
  metadata <- stage$metadata2 |>
    dplyr::filter(.data$sample_id %in% relative$sample_id) |>
    dplyr::slice(match(relative$sample_id, .data$sample_id))
  diagnostics <- design_diagnostics(
    metadata,
    covariates,
    minimum_group_n
  )
  empty_permanova <- tibble::tibble(
    term = "group_role",
    df = NA_real_,
    sum_of_squares = NA_real_,
    r_squared = NA_real_,
    f_value = NA_real_,
    p_value = NA_real_,
    permutations = permutations,
    permutation_seed = seed,
    model_n = diagnostics$model_n,
    group_1_n = diagnostics$group_1_n,
    group_2_n = diagnostics$group_2_n,
    formula = diagnostics$formula,
    model_status = diagnostics$status,
    model_message = diagnostics$reason,
    model_warnings = diagnostics$warnings
  )
  empty_dispersion <- tibble::tibble(
    distance = "bray_curtis",
    f_value = NA_real_,
    p_value = NA_real_,
    permutations = permutations,
    permutation_seed = seed + 1L,
    model_n = diagnostics$model_n,
    model_status = diagnostics$status,
    model_message = diagnostics$reason
  )
  if (identical(diagnostics$status, "not_estimable")) {
    return(list(
      permanova = empty_permanova,
      dispersion = empty_dispersion,
      pcoa = tibble::tibble(),
      explained = c(NA_real_, NA_real_)
    ))
  }
  model_ids <- diagnostics$data$sample_id
  relative <- relative |>
    dplyr::filter(.data$sample_id %in% model_ids) |>
    dplyr::slice(match(model_ids, .data$sample_id))
  metadata <- diagnostics$data |>
    dplyr::slice(match(relative$sample_id, .data$sample_id))
  abundance <- as.matrix(relative[, -1, drop = FALSE])
  rownames(abundance) <- relative$sample_id
  distance_obj <- vegan::vegdist(abundance, method = "bray")
  formula <- stats::reformulate(
    c("group_role", covariates),
    response = "distance_obj"
  )
  set.seed(seed)
  permanova_fit <- tryCatch(
    vegan::adonis2(
      formula,
      data = metadata,
      permutations = permutations,
      by = "margin"
    ),
    error = function(error) error
  )
  if (inherits(permanova_fit, "error")) {
    permanova <- empty_permanova |>
      dplyr::mutate(
        model_status = "not_estimable",
        model_message = paste0(
          "adonis2_error:",
          conditionMessage(permanova_fit)
        )
      )
  } else {
    table <- tibble::rownames_to_column(
      as.data.frame(permanova_fit),
      "term"
    )
    names(table) <- c(
      "term",
      "df",
      "sum_of_squares",
      "r_squared",
      "f_value",
      "p_value"
    )
    permanova <- table |>
      dplyr::filter(.data$term == "group_role") |>
      dplyr::mutate(
        permutations = permutations,
        permutation_seed = seed,
        model_n = nrow(metadata),
        group_1_n = sum(metadata$group_role == "group_1"),
        group_2_n = sum(metadata$group_role == "group_2"),
        formula = paste(deparse(formula), collapse = ""),
        model_status = diagnostics$status,
        model_message = "",
        model_warnings = diagnostics$warnings
      )
  }
  dispersion <- tryCatch({
    fit <- vegan::betadisper(distance_obj, metadata$group_role)
    set.seed(seed + 1L)
    test <- vegan::permutest(fit, permutations = permutations)
    tibble::tibble(
      distance = "bray_curtis",
      f_value = unname(test$tab[1, "F"]),
      p_value = unname(test$tab[1, "Pr(>F)"]),
      permutations = permutations,
      permutation_seed = seed + 1L,
      model_n = nrow(metadata),
      model_status = "completed",
      model_message = ""
    )
  }, error = function(error) {
    empty_dispersion |>
      dplyr::mutate(
        model_status = "not_estimable",
        model_message = paste0(
          "betadisper_error:",
          conditionMessage(error)
        )
      )
  })
  pcoa_fit <- tryCatch(
    stats::cmdscale(distance_obj, k = 2L, eig = TRUE),
    error = function(error) error
  )
  if (inherits(pcoa_fit, "error")) {
    pcoa <- tibble::tibble()
    explained <- c(NA_real_, NA_real_)
  } else {
    pcoa <- tibble::tibble(
      sample_id = rownames(pcoa_fit$points),
      PCoA1 = pcoa_fit$points[, 1],
      PCoA2 = pcoa_fit$points[, 2]
    ) |>
      dplyr::left_join(
        stage$metadata2 |>
          dplyr::select(
            "sample_id",
            "group_role",
            "group_label"
          ),
        by = "sample_id"
      )
    positive <- pcoa_fit$eig[pcoa_fit$eig > 0]
    explained <- if (length(positive) >= 2L) {
      pcoa_fit$eig[1:2] / sum(positive)
    } else {
      c(NA_real_, NA_real_)
    }
  }
  list(
    permanova = permanova,
    dispersion = dispersion,
    pcoa = pcoa,
    explained = explained
  )
}

run_composition_analysis <- function(
    stage,
    sample_ids,
    top_n) {
  relative <- stage$taxonomy_relative$genus |>
    dplyr::filter(.data$sample_id %in% sample_ids) |>
    tidyr::pivot_longer(
      -dplyr::all_of("sample_id"),
      names_to = "taxon",
      values_to = "relative_abundance"
    ) |>
    dplyr::left_join(
      stage$metadata2 |>
        dplyr::select(
          "sample_id",
          "group_role",
          "group_label"
        ),
      by = "sample_id"
    )
  summary <- relative |>
    dplyr::group_by(
      .data$group_role,
      .data$group_label,
      .data$taxon
    ) |>
    dplyr::summarise(
      mean_relative_abundance = mean(.data$relative_abundance),
      median_relative_abundance = stats::median(
        .data$relative_abundance
      ),
      prevalence = mean(.data$relative_abundance > 0),
      n_samples = dplyr::n(),
      .groups = "drop"
    )
  overall <- summary |>
    dplyr::group_by(.data$taxon) |>
    dplyr::summarise(
      overall_mean = stats::weighted.mean(
        .data$mean_relative_abundance,
        .data$n_samples
      ),
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::desc(.data$overall_mean))
  top_taxa <- utils::head(overall$taxon, top_n)
  plot_data <- summary |>
    dplyr::mutate(
      display_taxon = ifelse(
        .data$taxon %in% top_taxa,
        .data$taxon,
        "Other"
      )
    ) |>
    dplyr::group_by(
      .data$group_label,
      .data$display_taxon
    ) |>
    dplyr::summarise(
      mean_relative_abundance = sum(
        .data$mean_relative_abundance
      ),
      .groups = "drop"
    )
  list(
    summary = summary,
    top_taxa = top_taxa,
    plot_data = plot_data
  )
}

empty_da_results <- function() {
  tibble::tibble(
    taxon = character(),
    lfc = double(),
    std_error = double(),
    w_value = double(),
    p_value = double(),
    q_value = double(),
    significant_fdr = logical(),
    mean_relative_abundance_group_1 = double(),
    mean_relative_abundance_group_2 = double(),
    prevalence_group_1 = double(),
    prevalence_group_2 = double(),
    direction = character(),
    method = character(),
    coefficient = character(),
    formula = character(),
    model_n = integer(),
    group_1_n = integer(),
    group_2_n = integer(),
    model_status = character(),
    model_message = character(),
    model_warnings = character()
  )
}

run_ancombc2_analysis <- function(
    stage,
    sample_ids,
    covariates,
    minimum_group_n,
    prevalence_cut) {
  if (!requireNamespace("ANCOMBC", quietly = TRUE) ||
      !requireNamespace("phyloseq", quietly = TRUE)) {
    return(list(
      results = empty_da_results(),
      log = tibble::tibble(
        method = "ANCOMBC2",
        run_status = "not_estimable",
        message = "ANCOMBC or phyloseq is unavailable"
      )
    ))
  }
  counts <- stage$taxonomy_counts$genus |>
    dplyr::filter(.data$sample_id %in% sample_ids)
  metadata <- stage$metadata2 |>
    dplyr::filter(.data$sample_id %in% counts$sample_id) |>
    dplyr::slice(match(counts$sample_id, .data$sample_id))
  diagnostics <- design_diagnostics(
    metadata,
    covariates,
    minimum_group_n
  )
  if (identical(diagnostics$status, "not_estimable")) {
    return(list(
      results = empty_da_results(),
      log = tibble::tibble(
        method = "ANCOMBC2",
        run_status = "not_estimable",
        message = diagnostics$reason,
        formula = diagnostics$formula,
        model_n = diagnostics$model_n,
        group_1_n = diagnostics$group_1_n,
        group_2_n = diagnostics$group_2_n,
        model_warnings = diagnostics$warnings
      )
    ))
  }
  model_ids <- diagnostics$data$sample_id
  metadata <- diagnostics$data
  counts <- counts |>
    dplyr::filter(.data$sample_id %in% model_ids) |>
    dplyr::slice(match(model_ids, .data$sample_id))
  count_matrix <- as.matrix(counts[, -1, drop = FALSE])
  storage.mode(count_matrix) <- "double"
  prevalence <- colMeans(count_matrix > 0, na.rm = TRUE)
  retained <- names(prevalence)[prevalence >= prevalence_cut]
  count_matrix <- count_matrix[, retained, drop = FALSE]
  if (ncol(count_matrix) == 0L) {
    return(list(
      results = empty_da_results(),
      log = tibble::tibble(
        method = "ANCOMBC2",
        run_status = "not_estimable",
        message = "No genus passed the prevalence filter",
        retained_taxa_n = 0L,
        model_n = nrow(metadata)
      )
    ))
  }
  rownames(count_matrix) <- counts$sample_id
  sample_data <- as.data.frame(
    metadata[, c("sample_id", "group_role", covariates), drop = FALSE]
  )
  rownames(sample_data) <- sample_data$sample_id
  sample_data$sample_id <- NULL
  ps <- phyloseq::phyloseq(
    phyloseq::otu_table(
      t(count_matrix),
      taxa_are_rows = TRUE
    ),
    phyloseq::sample_data(sample_data)
  )
  formula_text <- paste(
    c("group_role", covariates),
    collapse = " + "
  )
  notices <- character()
  result <- tryCatch(
    withCallingHandlers(
      ANCOMBC::ancombc2(
        data = ps,
        fix_formula = formula_text,
        p_adj_method = "BH",
        pseudo_sens = FALSE,
        prv_cut = prevalence_cut,
        lib_cut = 0,
        group = "group_role",
        struc_zero = FALSE,
        neg_lb = FALSE,
        alpha = 0.05,
        n_cl = 1,
        verbose = FALSE,
        global = FALSE,
        pairwise = FALSE,
        dunnet = FALSE,
        trend = FALSE
      ),
      warning = function(warning) {
        notices <<- c(notices, conditionMessage(warning))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(error) error
  )
  if (inherits(result, "error")) {
    return(list(
      results = empty_da_results(),
      log = tibble::tibble(
        method = "ANCOMBC2",
        run_status = "not_estimable",
        message = conditionMessage(result),
        formula = formula_text,
        retained_taxa_n = length(retained),
        model_n = nrow(metadata),
        group_1_n = diagnostics$group_1_n,
        group_2_n = diagnostics$group_2_n,
        model_warnings = diagnostics$warnings,
        package_notices = paste(unique(notices), collapse = " | ")
      )
    ))
  }
  wide_result <- is.data.frame(result$res)
  if (wide_result) {
    coefficient_column <- grep(
      "^lfc_group_role",
      names(result$res),
      value = TRUE
    )
  } else {
    coefficient_column <- grep(
      "^group_role.*group_1$",
      colnames(result$res$lfc),
      value = TRUE
    )
    if (length(coefficient_column) != 1L) {
      coefficient_column <- grep(
        "^group_role",
        colnames(result$res$lfc),
        value = TRUE
      )
    }
  }
  if (length(coefficient_column) != 1L) {
    return(list(
      results = empty_da_results(),
      log = tibble::tibble(
        method = "ANCOMBC2",
        run_status = "not_estimable",
        message = "ANCOMBC2 group coefficient was not found",
        available_coefficients = paste(
          if (wide_result) {
            names(result$res)
          } else {
            colnames(result$res$lfc)
          },
          collapse = ";"
        ),
        formula = formula_text,
        retained_taxa_n = length(retained),
        model_n = nrow(metadata)
      )
    ))
  }
  coefficient_column <- coefficient_column[[1]]
  if (wide_result) {
    coefficient_suffix <- sub("^lfc_", "", coefficient_column)
    taxa <- if ("taxon" %in% names(result$res)) {
      as.character(result$res$taxon)
    } else {
      rownames(result$res)
    }
    get_column <- function(name) {
      prefixes <- c(
        lfc = "lfc",
        se = "se",
        W = "W",
        p_val = "p",
        q_val = "q",
        diff_abn = "diff"
      )
      column <- paste0(
        unname(prefixes[[name]]) %||% name,
        "_",
        coefficient_suffix
      )
      if (!column %in% names(result$res)) {
        return(rep(NA_real_, length(taxa)))
      }
      result$res[[column]]
    }
  } else {
    taxa <- rownames(result$res$lfc)
    get_column <- function(name) {
      matrix <- result$res[[name]]
      if (is.null(matrix) ||
          !coefficient_column %in% colnames(matrix)) {
        return(rep(NA_real_, length(taxa)))
      }
      as.vector(matrix[, coefficient_column])
    }
  }
  relative <- stage$taxonomy_relative$genus |>
    dplyr::filter(.data$sample_id %in% metadata$sample_id) |>
    dplyr::slice(match(metadata$sample_id, .data$sample_id)) |>
    tidyr::pivot_longer(
      -dplyr::all_of("sample_id"),
      names_to = "taxon",
      values_to = "relative_abundance"
    ) |>
    dplyr::left_join(
      metadata |>
        dplyr::select("sample_id", "group_role"),
      by = "sample_id"
    ) |>
    dplyr::group_by(.data$taxon, .data$group_role) |>
    dplyr::summarise(
      mean_relative_abundance = mean(.data$relative_abundance),
      prevalence = mean(.data$relative_abundance > 0),
      .groups = "drop"
    ) |>
    tidyr::pivot_wider(
      names_from = "group_role",
      values_from = c(
        "mean_relative_abundance",
        "prevalence"
      )
    )
  results <- tibble::tibble(
    taxon = taxa,
    lfc = as.numeric(get_column("lfc")),
    std_error = as.numeric(get_column("se")),
    w_value = as.numeric(get_column("W")),
    p_value = as.numeric(get_column("p_val")),
    q_value = as.numeric(get_column("q_val")),
    significant_fdr = as.logical(get_column("diff_abn"))
  ) |>
    dplyr::left_join(relative, by = "taxon") |>
    dplyr::mutate(
      direction = direction_from_estimate(.data$lfc),
      method = "ANCOMBC2",
      coefficient = coefficient_column,
      formula = formula_text,
      model_n = nrow(metadata),
      group_1_n = diagnostics$group_1_n,
      group_2_n = diagnostics$group_2_n,
      model_status = diagnostics$status,
      model_message = "",
      model_warnings = diagnostics$warnings
    ) |>
    dplyr::arrange(.data$q_value, .data$p_value)
  list(
    results = results,
    log = tibble::tibble(
      method = "ANCOMBC2",
      run_status = diagnostics$status,
      message = "",
      formula = formula_text,
      retained_taxa_n = length(retained),
      model_n = nrow(metadata),
      group_1_n = diagnostics$group_1_n,
      group_2_n = diagnostics$group_2_n,
      prevalence_cut = prevalence_cut,
      model_warnings = diagnostics$warnings,
      package_notices = paste(unique(notices), collapse = " | ")
    )
  )
}

plot_model_effects <- function(
    results,
    title,
    output_path,
    max_features = 25L) {
  data <- results |>
    dplyr::filter(
      .data$model_status %in% c(
        "completed",
        "completed_with_warning"
      ),
      is.finite(.data$estimate)
    ) |>
    dplyr::arrange(.data$q_value, .data$p_value) |>
    utils::head(max_features)
  if (nrow(data) == 0L) return(tibble::tibble())
  data <- data |>
    dplyr::mutate(
      feature_id = factor(
        .data$feature_id,
        levels = rev(.data$feature_id)
      ),
      fdr = ifelse(
        is.finite(.data$q_value) & .data$q_value <= 0.05,
        "FDR <= 0.05",
        "FDR > 0.05"
      )
    )
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$estimate,
      y = .data$feature_id,
      colour = .data$fdr
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "#6B7280"
    ) +
    ggplot2::geom_errorbar(
      ggplot2::aes(
        xmin = .data$conf_low,
        xmax = .data$conf_high
      ),
      width = 0.15,
      orientation = "y"
    ) +
    ggplot2::geom_point(size = 2.3) +
    ggplot2::scale_colour_manual(
      values = c(
        "FDR <= 0.05" = "#B23A48",
        "FDR > 0.05" = "#2F6B9A"
      )
    ) +
    ggplot2::labs(
      title = title,
      subtitle = "Adjusted group effect; positive values are higher in group 1",
      x = "Adjusted group effect (95% CI)",
      y = NULL,
      colour = NULL
    ) +
    pipeline_theme()
  save_plot_pair(plot, output_path, 9.5, 7)
}

plot_pcoa <- function(
    beta,
    group_1_label,
    group_2_label,
    title,
    output_path) {
  data <- beta$pcoa
  if (nrow(data) == 0L) return(tibble::tibble())
  colours <- stats::setNames(
    c("#B23A48", "#2F6B9A"),
    c(group_1_label, group_2_label)
  )
  shapes <- stats::setNames(
    c(17, 16),
    c(group_1_label, group_2_label)
  )
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$PCoA1,
      y = .data$PCoA2,
      colour = .data$group_label,
      shape = .data$group_label
    )
  ) +
    ggplot2::geom_point(size = 2.7, alpha = 0.82)
  group_counts <- table(data$group_label)
  if (all(group_counts >= 3L)) {
    plot <- plot +
      ggplot2::stat_ellipse(
        ggplot2::aes(linetype = .data$group_label),
        level = 0.95,
        linewidth = 0.8,
        show.legend = TRUE
      )
  }
  x_label <- if (is.finite(beta$explained[[1]])) {
    paste0(
      "PCoA1 (",
      scales::percent(beta$explained[[1]], accuracy = 0.1),
      ")"
    )
  } else {
    "PCoA1"
  }
  y_label <- if (is.finite(beta$explained[[2]])) {
    paste0(
      "PCoA2 (",
      scales::percent(beta$explained[[2]], accuracy = 0.1),
      ")"
    )
  } else {
    "PCoA2"
  }
  plot <- plot +
    ggplot2::scale_colour_manual(values = colours) +
    ggplot2::scale_shape_manual(values = shapes) +
    ggplot2::labs(
      title = title,
      subtitle = "Genus-level Bray-Curtis distance",
      x = x_label,
      y = y_label,
      colour = NULL,
      shape = NULL,
      linetype = NULL,
      caption = "Ellipses are descriptive; PERMANOVA is reported separately."
    ) +
    pipeline_theme()
  save_plot_pair(plot, output_path, 8.2, 6.3)
}

plot_composition <- function(
    composition,
    top_n,
    title,
    output_path) {
  data <- composition$plot_data
  if (nrow(data) == 0L) return(tibble::tibble())
  order <- c(composition$top_taxa, "Other")
  data$display_taxon <- factor(
    data$display_taxon,
    levels = rev(order)
  )
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$group_label,
      y = .data$mean_relative_abundance,
      fill = .data$display_taxon
    )
  ) +
    ggplot2::geom_col(
      width = 0.72,
      colour = "white",
      linewidth = 0.15
    ) +
    ggplot2::scale_y_continuous(
      labels = scales::label_percent(accuracy = 1),
      expand = ggplot2::expansion(mult = c(0, 0.03))
    ) +
    ggplot2::labs(
      title = title,
      subtitle = paste0(
        "Top ", top_n,
        " genera by overall mean; descriptive only"
      ),
      x = NULL,
      y = "Mean relative abundance",
      fill = "Genus"
    ) +
    pipeline_theme() +
    ggplot2::theme(legend.position = "right")
  save_plot_pair(plot, output_path, 10, 6.8)
}

plot_da_results <- function(
    results,
    title,
    output_path,
    max_features = 30L) {
  data <- results |>
    dplyr::filter(is.finite(.data$lfc)) |>
    dplyr::arrange(.data$q_value, .data$p_value) |>
    utils::head(max_features)
  if (nrow(data) == 0L) return(tibble::tibble())
  data <- data |>
    dplyr::mutate(
      taxon = factor(.data$taxon, levels = rev(.data$taxon)),
      fdr = ifelse(
        is.finite(.data$q_value) & .data$q_value <= 0.05,
        "FDR <= 0.05",
        "FDR > 0.05"
      )
    )
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$lfc,
      y = .data$taxon,
      colour = .data$fdr
    )
  ) +
    ggplot2::geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "#6B7280"
    ) +
    ggplot2::geom_point(size = 2.5) +
    ggplot2::scale_colour_manual(
      values = c(
        "FDR <= 0.05" = "#B23A48",
        "FDR > 0.05" = "#2F6B9A"
      )
    ) +
    ggplot2::labs(
      title = title,
      subtitle = "ANCOM-BC2 log-fold change; positive values are higher in group 1",
      x = "ANCOM-BC2 log-fold change",
      y = NULL,
      colour = NULL
    ) +
    pipeline_theme()
  save_plot_pair(plot, output_path, 9.5, 7.5)
}

make_branch_definition <- function(
    branch_id,
    branch_type,
    variable = "",
    covariates,
    selected_ids,
    selection_reason = "",
    precheck_reason = "") {
  list(
    branch_id = branch_id,
    branch_type = branch_type,
    variable = variable,
    covariates = covariates,
    selected_ids = selected_ids,
    selection_reason = selection_reason,
    precheck_reason = precheck_reason
  )
}

build_branch_sample_audit <- function(stage, branch) {
  audit_columns <- unique(c(
    branch$variable,
    branch$covariates
  ))
  audit_columns <- audit_columns[
    !is.na(audit_columns) & nzchar(audit_columns)
  ]
  audit <- stage$sample_audit |>
    dplyr::left_join(
      stage$metadata2 |>
        dplyr::select(
          "sample_id",
          dplyr::all_of(audit_columns)
        ),
      by = "sample_id"
    ) |>
    dplyr::mutate(
      branch_id = branch$branch_id,
      branch_type = branch$branch_type,
      modified_variable = branch$variable,
      selected_before_complete_case = .data$sample_id %in%
        branch$selected_ids
    )
  complete_columns <- intersect(
    branch$covariates,
    names(audit)
  )
  audit$covariate_complete <- if (
    length(complete_columns) == 0L
  ) {
    TRUE
  } else {
    stats::complete.cases(
      audit[, complete_columns, drop = FALSE]
    )
  }
  audit |>
    dplyr::mutate(
      included_after_covariate_check =
        .data$selected_before_complete_case &
          .data$covariate_complete,
      exclusion_reason = dplyr::case_when(
        !.data$selected_before_complete_case ~
          branch$selection_reason,
        !.data$covariate_complete ~
          "missing_requested_covariate",
        TRUE ~ ""
      )
    )
}

combine_model_results <- function(
    report_results,
    alpha_results,
    beta) {
  numeric <- dplyr::bind_rows(
    report_results,
    alpha_results
  ) |>
    dplyr::mutate(
      r_squared = NA_real_,
      permutations = NA_integer_,
      test_role = "adjusted_group_coefficient"
    )
  permanova <- if (nrow(beta$permanova) == 0L) {
    tibble::tibble()
  } else {
    beta$permanova |>
      dplyr::transmute(
      result_type = "beta_permanova",
      feature_id = "bray_curtis",
      estimate = NA_real_,
      std_error = NA_real_,
      statistic = .data$f_value,
      p_value,
      q_value = NA_real_,
      conf_low = NA_real_,
      conf_high = NA_real_,
      group_1_mean = NA_real_,
      group_2_mean = NA_real_,
      model_n,
      group_1_n,
      group_2_n,
      formula,
      model_status,
      model_message,
      model_warnings,
      adjusted_r_squared = NA_real_,
      residual_sigma = NA_real_,
      max_cooks_distance = NA_real_,
      direction = "not_applicable",
      r_squared,
      permutations,
      test_role = "marginal_group_effect"
    )
  }
  dispersion <- if (nrow(beta$dispersion) == 0L) {
    tibble::tibble()
  } else {
    beta$dispersion |>
      dplyr::transmute(
      result_type = "beta_dispersion",
      feature_id = "bray_curtis",
      estimate = NA_real_,
      std_error = NA_real_,
      statistic = .data$f_value,
      p_value,
      q_value = NA_real_,
      conf_low = NA_real_,
      conf_high = NA_real_,
      group_1_mean = NA_real_,
      group_2_mean = NA_real_,
      model_n,
      group_1_n = NA_integer_,
      group_2_n = NA_integer_,
      formula = "",
      model_status,
      model_message,
      model_warnings = "",
      adjusted_r_squared = NA_real_,
      residual_sigma = NA_real_,
      max_cooks_distance = NA_real_,
      direction = "not_applicable",
      r_squared = NA_real_,
      permutations,
      test_role = "dispersion_check"
    )
  }
  dplyr::bind_rows(numeric, permanova, dispersion)
}

compare_branch_to_main <- function(main, branch) {
  compare_numeric <- function(main_data, branch_data, result_type) {
    if (nrow(main_data) == 0L || nrow(branch_data) == 0L) {
      return(tibble::tibble())
    }
    main_data |>
      dplyr::select(
        feature_id,
        main_estimate = estimate,
        main_p_value = p_value,
        main_q_value = q_value,
        main_direction = direction,
        main_model_n = model_n
      ) |>
      dplyr::inner_join(
        branch_data |>
          dplyr::select(
            feature_id,
            branch_estimate = estimate,
            branch_p_value = p_value,
            branch_q_value = q_value,
            branch_direction = direction,
            branch_model_n = model_n
          ),
        by = "feature_id"
      ) |>
      dplyr::mutate(
        result_type = result_type,
        effect_change = .data$branch_estimate -
          .data$main_estimate,
        same_direction = .data$main_direction ==
          .data$branch_direction,
        interpretation = dplyr::case_when(
          is.na(.data$main_estimate) |
            is.na(.data$branch_estimate) ~ "not_assessable",
          !.data$same_direction ~ "direction_reversed",
          abs(.data$main_estimate) <
            .Machine$double.eps ~ "same_direction",
          abs(.data$branch_estimate / .data$main_estimate) <
            0.75 ~ "attenuated",
          abs(.data$branch_estimate / .data$main_estimate) >
            1.25 ~ "strengthened",
          TRUE ~ "similar_effect"
        )
      ) |>
      dplyr::select(
        "result_type",
        dplyr::everything()
      )
  }
  report <- compare_numeric(
    main$report_results,
    branch$report_results,
    "report_metric"
  )
  alpha <- compare_numeric(
    main$alpha_results,
    branch$alpha_results,
    "alpha_diversity"
  )
  da <- tibble::tibble()
  if (nrow(main$da$results) > 0L &&
      nrow(branch$da$results) > 0L) {
    da <- main$da$results |>
      dplyr::select(
        feature_id = taxon,
        main_estimate = lfc,
        main_p_value = p_value,
        main_q_value = q_value,
        main_direction = direction,
        main_model_n = model_n
      ) |>
      dplyr::inner_join(
        branch$da$results |>
          dplyr::select(
            feature_id = taxon,
            branch_estimate = lfc,
            branch_p_value = p_value,
            branch_q_value = q_value,
            branch_direction = direction,
            branch_model_n = model_n
          ),
        by = "feature_id"
      ) |>
      dplyr::mutate(
        result_type = "differential_abundance",
        effect_change = .data$branch_estimate -
          .data$main_estimate,
        same_direction = .data$main_direction ==
          .data$branch_direction,
        interpretation = dplyr::case_when(
          is.na(.data$main_estimate) |
            is.na(.data$branch_estimate) ~ "not_assessable",
          !.data$same_direction ~ "direction_reversed",
          abs(.data$main_estimate) <
            .Machine$double.eps ~ "same_direction",
          abs(.data$branch_estimate / .data$main_estimate) <
            0.75 ~ "attenuated",
          abs(.data$branch_estimate / .data$main_estimate) >
            1.25 ~ "strengthened",
          TRUE ~ "similar_effect"
        )
      ) |>
      dplyr::select(
        "result_type",
        dplyr::everything()
      )
  }
  beta <- tibble::tibble()
  if (nrow(main$beta$permanova) > 0L &&
      nrow(branch$beta$permanova) > 0L) {
    beta <- tibble::tibble(
      result_type = "beta_permanova",
      feature_id = "bray_curtis",
      main_estimate = main$beta$permanova$r_squared[[1]],
      branch_estimate = branch$beta$permanova$r_squared[[1]],
      main_p_value = main$beta$permanova$p_value[[1]],
      branch_p_value = branch$beta$permanova$p_value[[1]],
      main_q_value = NA_real_,
      branch_q_value = NA_real_,
      main_direction = "not_applicable",
      branch_direction = "not_applicable",
      main_model_n = main$beta$permanova$model_n[[1]],
      branch_model_n = branch$beta$permanova$model_n[[1]],
      effect_change = branch$beta$permanova$r_squared[[1]] -
        main$beta$permanova$r_squared[[1]],
      same_direction = NA,
      interpretation = "descriptive_r_squared_comparison"
    )
  }
  dplyr::bind_rows(report, alpha, beta, da)
}

plot_comparison_scatter <- function(
    comparison,
    title,
    output_path) {
  required <- c(
    "main_estimate",
    "branch_estimate",
    "result_type"
  )
  if (nrow(comparison) == 0L ||
      !all(required %in% names(comparison))) {
    return(tibble::tibble())
  }
  data <- comparison |>
    dplyr::filter(
      is.finite(.data$main_estimate),
      is.finite(.data$branch_estimate),
      .data$result_type != "beta_permanova"
    )
  if (nrow(data) == 0L) return(tibble::tibble())
  plot <- ggplot2::ggplot(
    data,
    ggplot2::aes(
      x = .data$main_estimate,
      y = .data$branch_estimate,
      colour = .data$result_type
    )
  ) +
    ggplot2::geom_abline(
      slope = 1,
      intercept = 0,
      linetype = "dashed",
      colour = "#6B7280"
    ) +
    ggplot2::geom_hline(
      yintercept = 0,
      colour = "#D1D5DB"
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = "#D1D5DB"
    ) +
    ggplot2::geom_point(alpha = 0.65, size = 1.8) +
    ggplot2::facet_wrap(
      ggplot2::vars(.data$result_type),
      scales = "free"
    ) +
    ggplot2::labs(
      title = title,
      subtitle = "Points on the diagonal retain the main-analysis effect estimate",
      x = "Main-analysis effect",
      y = "Branch or scope effect",
      colour = NULL
    ) +
    pipeline_theme()
  save_plot_pair(plot, output_path, 8.2, 7)
}

extract_microbiome_signals <- function(result, prefix) {
  alpha <- result$alpha_results |>
    dplyr::transmute(
      result_type = "alpha_diversity",
      feature_id = .data$feature_id,
      effect = .data$estimate,
      p_value = .data$p_value,
      q_value = .data$q_value,
      direction = .data$direction,
      group_1_mean = .data$group_1_mean,
      group_2_mean = .data$group_2_mean,
      model_n = .data$model_n,
      model_status = .data$model_status
    )
  da <- result$da$results |>
    dplyr::transmute(
      result_type = "differential_abundance",
      feature_id = .data$taxon,
      effect = .data$lfc,
      p_value = .data$p_value,
      q_value = .data$q_value,
      direction = .data$direction,
      group_1_mean = .data$mean_relative_abundance_group_1,
      group_2_mean = .data$mean_relative_abundance_group_2,
      model_n = .data$model_n,
      model_status = .data$model_status
    )
  dplyr::bind_rows(alpha, da) |>
    dplyr::rename_with(
      function(name) paste0(prefix, "_", name),
      -dplyr::all_of(c("result_type", "feature_id"))
    )
}

is_fdr_supported <- function(q_value) {
  !is.na(q_value) & is.finite(q_value) & q_value <= 0.05
}

same_nonzero_direction <- function(first, second) {
  is.finite(first) & is.finite(second) &
    sign(first) != 0 & sign(first) == sign(second)
}

opposite_nonzero_direction <- function(first, second) {
  is.finite(first) & is.finite(second) &
    sign(first) != 0 & sign(second) != 0 &
    sign(first) == -sign(second)
}

classify_cross_aim_pattern <- function(data) {
  aim1_supported <- is_fdr_supported(data$aim1_q_value)
  aim2_supported <- is_fdr_supported(data$aim2_q_value)
  aim3_supported <- is_fdr_supported(data$aim3_q_value)
  all_available <- is.finite(data$aim1_effect) &
    is.finite(data$aim2_effect) &
    is.finite(data$aim3_effect) &
    !is.na(data$aim1_q_value) &
    !is.na(data$aim2_q_value) &
    !is.na(data$aim3_q_value)
  aim1_aim2_same <- same_nonzero_direction(
    data$aim1_effect,
    data$aim2_effect
  )
  aim1_aim2_opposite <- opposite_nonzero_direction(
    data$aim1_effect,
    data$aim2_effect
  )
  aim1_aim3_same <- same_nonzero_direction(
    data$aim1_effect,
    data$aim3_effect
  )
  aim2_aim3_opposite <- opposite_nonzero_direction(
    data$aim2_effect,
    data$aim3_effect
  )
  dplyr::case_when(
    !all_available ~ "not_comparable_missing_result",
    aim1_supported & aim2_supported &
      aim1_aim2_same & !aim3_supported ~
      "compatible_with_shared_pattern",
    aim1_supported & aim2_supported &
      aim1_aim2_same & aim3_supported ~
      "shared_direction_different_magnitude",
    aim1_supported & aim2_supported &
      aim1_aim2_opposite & aim3_supported &
      aim1_aim3_same ~
      "opposing_phenotype_patterns",
    aim1_supported & !aim2_supported &
      aim3_supported & aim1_aim3_same ~
      "potential_epilepsy_specific_signal",
    !aim1_supported & aim2_supported &
      aim3_supported & aim2_aim3_opposite ~
      "potential_anxiety_specific_signal",
    !aim1_supported & !aim2_supported &
      aim3_supported ~
      "between_phenotype_difference_unresolved",
    aim1_supported & !aim2_supported &
      !aim3_supported ~
      "aim1_only_no_direct_phenotype_difference",
    !aim1_supported & aim2_supported &
      !aim3_supported ~
      "aim2_only_no_direct_phenotype_difference",
    !aim1_supported & !aim2_supported &
      !aim3_supported ~
      "no_stable_signal_supported",
    TRUE ~ "inconclusive_mixed_pattern"
  )
}

cross_aim_interpretation_boundary <- function(pattern_class) {
  dplyr::case_when(
    pattern_class == "compatible_with_shared_pattern" ~
      paste(
        "Compatible with a shared pattern; a non-significant Aim 3",
        "contrast is not evidence of equivalence."
      ),
    pattern_class == "shared_direction_different_magnitude" ~
      paste(
        "Both phenotypes differ from Healthy in the same direction,",
        "but the direct contrast suggests different magnitude."
      ),
    pattern_class == "opposing_phenotype_patterns" ~
      paste(
        "The two Healthy-referenced effects are opposite and the",
        "direct contrast is directionally compatible."
      ),
    pattern_class == "potential_epilepsy_specific_signal" ~
      paste(
        "Potential Epilepsy-dominant association; non-significance",
        "in Aim 2 does not prove absence in Anxiety."
      ),
    pattern_class == "potential_anxiety_specific_signal" ~
      paste(
        "Potential Anxiety-dominant association; non-significance",
        "in Aim 1 does not prove absence in Epilepsy."
      ),
    pattern_class == "between_phenotype_difference_unresolved" ~
      paste(
        "Aim 3 differs, but Healthy-referenced contrasts do not",
        "identify which phenotype is abnormal."
      ),
    pattern_class == "aim1_only_no_direct_phenotype_difference" ~
      paste(
        "Aim 1 is FDR-supported without a direct Epilepsy-Anxiety",
        "difference; do not call phenotype-specific."
      ),
    pattern_class == "aim2_only_no_direct_phenotype_difference" ~
      paste(
        "Aim 2 is FDR-supported without a direct Epilepsy-Anxiety",
        "difference; do not call phenotype-specific."
      ),
    pattern_class == "no_stable_signal_supported" ~
      "The current data do not support a stable shared or phenotype-specific signal.",
    pattern_class == "not_comparable_missing_result" ~
      "At least one Aim lacks an estimable result for this feature.",
    TRUE ~
      "The three contrasts do not form a directionally coherent pattern."
  )
}

prepare_cross_aim_scope <- function(
    aim1_result,
    aim2_result,
    aim3_result,
    scope) {
  result <- purrr::reduce(
    list(
      extract_microbiome_signals(aim1_result, "aim1"),
      extract_microbiome_signals(aim2_result, "aim2"),
      extract_microbiome_signals(aim3_result, "aim3")
    ),
    dplyr::full_join,
    by = c("result_type", "feature_id")
  )
  result$pattern_class <- classify_cross_aim_pattern(result)
  result |>
    dplyr::mutate(
      scope = scope,
      interpretation_boundary =
        cross_aim_interpretation_boundary(.data$pattern_class),
      aim1_contrast = "Epilepsy_vs_Healthy",
      aim2_contrast = "Anxiety_vs_Healthy",
      aim3_contrast = "Epilepsy_vs_Anxiety",
      aim3_positive_effect_means =
        "higher_in_Epilepsy_than_Anxiety",
      .before = 1
    )
}

summarise_signal_robustness <- function(comparison, prefix) {
  keys <- c("result_type", "feature_id")
  if (is.null(comparison) || nrow(comparison) == 0L) {
    output <- tibble::tibble(
      result_type = character(),
      feature_id = character(),
      robustness_comparable_branch_n = integer(),
      robustness_same_direction_n = integer(),
      robustness_direction_consistency = double(),
      robustness_fdr_retained_n = integer()
    )
  } else {
    output <- comparison |>
      dplyr::filter(
        .data$result_type %in%
          c("alpha_diversity", "differential_abundance"),
        is.finite(.data$main_estimate),
        is.finite(.data$branch_estimate)
      ) |>
      dplyr::mutate(
        same_direction_flag =
          tolower(as.character(.data$same_direction)) == "true",
        branch_fdr_flag =
          is_fdr_supported(.data$branch_q_value)
      ) |>
      dplyr::group_by(.data$result_type, .data$feature_id) |>
      dplyr::summarise(
        robustness_comparable_branch_n = dplyr::n(),
        robustness_same_direction_n =
          sum(.data$same_direction_flag, na.rm = TRUE),
        robustness_direction_consistency =
          mean(.data$same_direction_flag, na.rm = TRUE),
        robustness_fdr_retained_n =
          sum(.data$branch_fdr_flag, na.rm = TRUE),
        .groups = "drop"
      )
  }
  output |>
    dplyr::rename_with(
      function(name) paste0(prefix, "_", name),
      -dplyr::all_of(keys)
    )
}

cross_aim_rule_table <- function() {
  tibble::tribble(
    ~pattern_class, ~operational_pattern, ~allowed_interpretation,
    "potential_epilepsy_specific_signal",
    "Aim 1 FDR; Aim 3 FDR with compatible direction; Aim 2 not FDR",
    "Supports a potential Epilepsy-dominant association, not proof of specificity.",
    "potential_anxiety_specific_signal",
    "Aim 2 FDR; Aim 3 FDR with compatible direction; Aim 1 not FDR",
    "Supports a potential Anxiety-dominant association, not proof of specificity.",
    "compatible_with_shared_pattern",
    "Aim 1 and Aim 2 FDR in the same direction; Aim 3 not FDR",
    "Compatible with a shared pattern; Aim 3 non-significance is not equivalence.",
    "shared_direction_different_magnitude",
    "Aim 1 and Aim 2 FDR in the same direction; Aim 3 also FDR",
    "Both phenotypes shift in the same direction versus Healthy but differ in magnitude.",
    "opposing_phenotype_patterns",
    "Aim 1 and Aim 2 FDR in opposite directions; Aim 3 FDR and directionally compatible",
    "Supports a phenotype-differentiating pattern after confounder checks.",
    "between_phenotype_difference_unresolved",
    "Aim 3 FDR; Aim 1 and Aim 2 not FDR",
    "A direct difference exists, but Healthy references do not locate abnormality.",
    "aim1_only_no_direct_phenotype_difference",
    "Aim 1 FDR; Aim 2 and Aim 3 not FDR",
    "Aim 1-only support without evidence of a direct disease-group difference.",
    "aim2_only_no_direct_phenotype_difference",
    "Aim 2 FDR; Aim 1 and Aim 3 not FDR",
    "Aim 2-only support without evidence of a direct disease-group difference.",
    "no_stable_signal_supported",
    "No FDR support in Aim 1, Aim 2 or Aim 3",
    "Current data do not support a stable shared or phenotype-specific signal.",
    "inconclusive_mixed_pattern",
    "Other or directionally inconsistent combination",
    "Do not assign a shared or phenotype-specific label.",
    "not_comparable_missing_result",
    "At least one Aim lacks an estimable result",
    "No three-way classification is made."
  )
}

build_aim3_cross_aim_integration <- function(
    aim1_primary,
    aim2_primary,
    aim3_primary,
    aim1_broader,
    aim2_broader,
    aim3_broader,
    aim1_robustness,
    aim2_robustness,
    aim3_robustness) {
  primary <- prepare_cross_aim_scope(
    aim1_primary,
    aim2_primary,
    aim3_primary,
    "primary_strict"
  )
  broader <- prepare_cross_aim_scope(
    aim1_broader,
    aim2_broader,
    aim3_broader,
    "broader_scope"
  ) |>
    dplyr::select(
      "result_type", "feature_id",
      dplyr::starts_with("aim"),
      broader_pattern_class = pattern_class,
      broader_interpretation_boundary =
        interpretation_boundary
    ) |>
    dplyr::rename_with(
      function(name) paste0("broader_", name),
      -dplyr::all_of(c(
        "result_type",
        "feature_id",
        "broader_pattern_class",
        "broader_interpretation_boundary"
      ))
    )
  matrix <- primary |>
    dplyr::rename(
      primary_pattern_class = pattern_class,
      primary_interpretation_boundary =
        interpretation_boundary
    ) |>
    dplyr::left_join(
      broader,
      by = c("result_type", "feature_id")
    ) |>
    dplyr::left_join(
      summarise_signal_robustness(
        aim1_robustness,
        "aim1"
      ),
      by = c("result_type", "feature_id")
    ) |>
    dplyr::left_join(
      summarise_signal_robustness(
        aim2_robustness,
        "aim2"
      ),
      by = c("result_type", "feature_id")
    ) |>
    dplyr::left_join(
      summarise_signal_robustness(
        aim3_robustness,
        "aim3"
      ),
      by = c("result_type", "feature_id")
    ) |>
    dplyr::mutate(
      broader_pattern_class = dplyr::coalesce(
        .data$broader_pattern_class,
        "not_comparable_missing_result"
      ),
      broader_interpretation_boundary = dplyr::coalesce(
        .data$broader_interpretation_boundary,
        paste(
          "The broader-scope result is unavailable after",
          "scope-specific filtering; no cross-scope classification is made."
        )
      ),
      primary_broader_class_consistent =
        .data$primary_pattern_class ==
          .data$broader_pattern_class
    ) |>
    dplyr::relocate(
      "primary_broader_class_consistent",
      .before = "broader_interpretation_boundary"
    ) |>
    dplyr::arrange(
      .data$result_type,
      .data$primary_pattern_class,
      .data$feature_id
    )
  summary <- dplyr::bind_rows(
    primary |>
      dplyr::count(
        .data$scope,
        .data$result_type,
        .data$pattern_class,
        name = "feature_n"
      ),
    prepare_cross_aim_scope(
      aim1_broader,
      aim2_broader,
      aim3_broader,
      "broader_scope"
    ) |>
      dplyr::count(
        .data$scope,
        .data$result_type,
        .data$pattern_class,
        name = "feature_n"
      )
  ) |>
    dplyr::arrange(
      .data$scope,
      .data$result_type,
      dplyr::desc(.data$feature_n),
      .data$pattern_class
    )
  list(
    rules = cross_aim_rule_table(),
    summary = summary,
    matrix = matrix
  )
}

write_aim1_review_summary <- function(
    all_results,
    scope_comparisons,
    output_root) {
  aim1_ids <- c(
    primary_strict = "aim1_primary",
    report_extension = "aim1_report_extension",
    broader_scope = "aim1_broader"
  )
  if (!all(unname(aim1_ids) %in% names(all_results))) {
    return(NULL)
  }

  all_branches <- dplyr::bind_rows(lapply(
    names(aim1_ids),
    function(analysis_set) {
      all_results[[aim1_ids[[analysis_set]]]]$overview |>
        dplyr::mutate(
          analysis_set = analysis_set,
          .before = 1
        )
    }
  ))
  analysis_set_overview <- all_branches |>
    dplyr::filter(.data$branch_id == "main")

  aim1_scope_names <- c(
    "aim1_primary_vs_aim1_report_extension",
    "aim1_primary_vs_aim1_broader"
  )
  scope_comparison <- dplyr::bind_rows(
    scope_comparisons[intersect(
      aim1_scope_names,
      names(scope_comparisons)
    )]
  )

  robustness_decisions <- dplyr::bind_rows(lapply(
    names(aim1_ids),
    function(analysis_set) {
      all_results[[aim1_ids[[analysis_set]]]][[
        "robustness_decision_audit"
      ]] |>
        dplyr::mutate(
          analysis_set = analysis_set,
          .before = 1
        )
    }
  ))

  output_index <- tibble::tribble(
    ~output_group, ~contents, ~level,
    "Run summary",
    paste(
      "sample counts, design status, FDR hit counts,",
      "PERMANOVA and dispersion p values"
    ),
    "every branch",
    "Model results",
    paste(
      "all eligible report metrics, alpha diversity,",
      "PERMANOVA and dispersion"
    ),
    "every branch",
    "DA results",
    paste(
      "genus-level ANCOM-BC2 estimates, p/q values,",
      "prevalence and group means"
    ),
    "taxonomy-enabled branches",
    "Composition",
    "top-genus relative abundance summaries",
    "taxonomy-enabled branches",
    "Sample audit",
    "inclusion, exclusion and covariate availability by sample",
    "every branch",
    "Design diagnostics",
    "variation, complete cases, model rank, residual df and warnings",
    "every branch",
    "Figures",
    paste(
      "report forest, alpha forest, PCoA, composition,",
      "DA volcano and comparison plots"
    ),
    "as estimable",
    "Workbook",
    "formatted Excel copy of the branch or summary CSV tables",
    "every branch and summary"
  )

  review_dir <- make_dir(file.path(
    output_root,
    "Aim1",
    "review_summary"
  ))
  write_csv_safe(
    analysis_set_overview,
    file.path(review_dir, "00_analysis_set_overview.csv")
  )
  write_csv_safe(
    all_branches,
    file.path(review_dir, "01_all_branch_overview.csv")
  )
  write_csv_safe(
    scope_comparison,
    file.path(review_dir, "02_scope_comparison.csv")
  )
  write_csv_safe(
    output_index,
    file.path(review_dir, "04_output_type_index.csv")
  )
  write_csv_safe(
    robustness_decisions,
    file.path(review_dir, "05_robustness_decisions.csv")
  )
  write_workbook_spec(
    review_dir,
    "Aim 1 review summary",
    c(
      "Analysis Sets" = "00_analysis_set_overview.csv",
      "All Branches" = "01_all_branch_overview.csv",
      "Scope Comparison" = "02_scope_comparison.csv",
      "Output Index" = "04_output_type_index.csv",
      "Robustness Decisions" = "05_robustness_decisions.csv"
    ),
    workbook_name = "aim1_review_summary.xlsx"
  )
  invisible(review_dir)
}

build_robustness_decision_audit <- function(
    stage,
    analysis_definition,
    decision_registry) {
  decisions <- decision_registry |>
    dplyr::filter(
      .data$aim_id == analysis_definition$aim_id
    )
  purrr::map_dfr(
    seq_len(nrow(decisions)),
    function(index) {
      decision <- decisions[index, , drop = FALSE]
      variable <- decision$variable[[1]]
      variable_exists <- variable %in% names(stage$metadata2)
      values <- if (variable_exists) {
        tolower(clean_text(stage$metadata2[[variable]]))
      } else {
        rep(NA_character_, nrow(stage$metadata2))
      }
      group_1 <- stage$metadata2$group_role == "group_1"
      group_2 <- stage$metadata2$group_role == "group_2"
      marked <- !is.na(values) & values == "yes"
      nonmissing <- !is.na(values)
      missing_fraction <- mean(!nonmissing)
      execution_decision <- dplyr::case_when(
        !variable_exists ~ "not_run_variable_missing",
        decision$variable_class[[1]] ==
          "sample_quality_exclusion_sensitivity" &&
          all(is.na(values)) ~
          "not_run_analysis_set_unaffected",
        decision$variable_class[[1]] ==
          "extended_covariate" ~ "run",
        sum(marked) > 0L ~ "run",
        TRUE ~ "not_run_no_marked_samples"
      )
      interpretation_tier <- dplyr::case_when(
        execution_decision != "run" ~ "not_run",
        decision$variable_class[[1]] ==
          "sample_quality_exclusion_sensitivity" ~
          "sample_quality_qc_exclusion",
        variable == "setting" &&
          missing_fraction > 0.50 ~
          "exploratory_high_missingness",
        variable == "antiepileptic_medication_flag" ~
          "exploratory_disease_linked_treatment_exclusion",
        TRUE ~ "standard_robustness"
      )
      execution_reason <- dplyr::case_when(
        execution_decision == "not_run_variable_missing" ~
          "Variable is absent from the analysis metadata.",
        execution_decision ==
          "not_run_analysis_set_unaffected" ~
          paste0(
            "This analysis set contains neither Healthy nor loose ",
            "Anxiety samples and is unaffected by the borderline-read ",
            "QC exclusion."
          ),
        execution_decision == "not_run_no_marked_samples" ~
          paste0(
            "No sample is marked yes; exclusion would reproduce ",
            "the main-analysis dataset exactly."
          ),
        TRUE ~ decision$biological_or_design_rationale[[1]]
      )
      dplyr::bind_cols(
        tibble::tibble(
          analysis_id = stage$analysis_id,
          analysis_role = analysis_definition$analysis_role
        ),
        decision,
        tibble::tibble(
          variable_exists = variable_exists,
          selected_sample_n = nrow(stage$metadata2),
          nonmissing_n = sum(nonmissing),
          missing_n = sum(!nonmissing),
          missing_fraction = missing_fraction,
          group_1_nonmissing_n = sum(nonmissing & group_1),
          group_2_nonmissing_n = sum(nonmissing & group_2),
          marked_yes_n = sum(marked),
          group_1_marked_yes_n = sum(marked & group_1),
          group_2_marked_yes_n = sum(marked & group_2),
          remaining_after_exclusion_n =
            nrow(stage$metadata2) - sum(marked),
          execution_decision = execution_decision,
          execution_reason = execution_reason,
          interpretation_tier = interpretation_tier
        )
      )
    }
  )
}

write_workbook_spec <- function(
    output_dir,
    title,
    sheet_files,
    workbook_name = "results.xlsx") {
  sheet_files <- sheet_files[file.exists(
    file.path(output_dir, unname(sheet_files))
  )]
  specification <- list(
    title = title,
    output = workbook_name,
    sheets = lapply(names(sheet_files), function(name) {
      list(
        name = name,
        csv = unname(sheet_files[[name]])
      )
    })
  )
  jsonlite::write_json(
    specification,
    file.path(output_dir, "workbook_spec.json"),
    pretty = TRUE,
    auto_unbox = TRUE
  )
  invisible(specification)
}

build_workbook_from_spec <- function(spec_path) {
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    pipeline_stop(
      "Package 'openxlsx' is required to build formatted workbooks."
    )
  }
  spec_dir <- dirname(spec_path)
  specification <- jsonlite::read_json(
    spec_path,
    simplifyVector = TRUE
  )
  sheets <- specification$sheets
  if (!is.data.frame(sheets) || nrow(sheets) == 0L) {
    pipeline_stop("Workbook specification contains no sheets: ", spec_path)
  }

  workbook <- openxlsx::createWorkbook(
    creator = "Canine microbiome dissertation analysis"
  )
  title_style <- openxlsx::createStyle(
    fontSize = 14,
    textDecoration = "bold",
    fontColour = "#1F2937"
  )
  header_style <- openxlsx::createStyle(
    textDecoration = "bold",
    fontColour = "#FFFFFF",
    fgFill = "#1F4E78",
    halign = "center",
    valign = "center",
    wrapText = TRUE
  )

  for (index in seq_len(nrow(sheets))) {
    sheet_name <- as.character(sheets$name[[index]])
    csv_path <- file.path(spec_dir, as.character(sheets$csv[[index]]))
    if (!file.exists(csv_path)) {
      pipeline_stop("Workbook source CSV is missing: ", csv_path)
    }
    data <- readr::read_csv(
      csv_path,
      show_col_types = FALSE,
      progress = FALSE,
      locale = readr::locale(encoding = "UTF-8")
    )
    openxlsx::addWorksheet(
      workbook,
      sheet_name,
      gridLines = FALSE,
      tabColour = "#4472C4"
    )
    openxlsx::writeData(
      workbook,
      sheet_name,
      specification$title,
      startRow = 1L,
      startCol = 1L
    )
    openxlsx::addStyle(
      workbook,
      sheet_name,
      title_style,
      rows = 1L,
      cols = 1L,
      stack = TRUE
    )
    openxlsx::writeDataTable(
      workbook,
      sheet_name,
      as.data.frame(data),
      startRow = 3L,
      startCol = 1L,
      tableStyle = "TableStyleMedium2",
      headerStyle = header_style,
      withFilter = TRUE
    )
    widths <- vapply(names(data), function(column) {
      values <- c(column, utils::head(as.character(data[[column]]), 1000L))
      min(50, max(10, max(nchar(values), na.rm = TRUE) + 2))
    }, numeric(1))
    openxlsx::setColWidths(
      workbook,
      sheet_name,
      cols = seq_along(widths),
      widths = widths
    )
    openxlsx::freezePane(
      workbook,
      sheet_name,
      firstActiveRow = 4L,
      firstActiveCol = 2L
    )
    openxlsx::setRowHeights(workbook, sheet_name, rows = 3L, heights = 30)
    openxlsx::pageSetup(
      workbook,
      sheet_name,
      orientation = "landscape",
      fitToWidth = 1L,
      fitToHeight = 0L
    )
  }

  workbook_path <- file.path(spec_dir, specification$output)
  openxlsx::saveWorkbook(workbook, workbook_path, overwrite = FALSE)
  tibble::tibble(
    specification = path_for_manifest(spec_path),
    workbook = path_for_manifest(workbook_path),
    sheet_n = nrow(sheets)
  )
}

build_all_workbooks <- function(output_root) {
  specifications <- sort(list.files(
    output_root,
    pattern = "^workbook_spec\\.json$",
    recursive = TRUE,
    full.names = TRUE
  ))
  if (length(specifications) == 0L) return(tibble::tibble())
  dplyr::bind_rows(lapply(specifications, build_workbook_from_spec))
}

run_analysis_branch <- function(
    stage,
    analysis_definition,
    project_config,
    branch,
    output_dir,
    main_result = NULL,
    sample_audit_stage = NULL) {
  make_dir(output_dir)
  figure_dir <- make_dir(file.path(output_dir, "figures"))
  if (is.null(sample_audit_stage)) {
    sample_audit_stage <- stage
  }
  sample_audit <- build_branch_sample_audit(
    sample_audit_stage,
    branch
  )
  write_csv_safe(
    sample_audit,
    file.path(output_dir, "01_sample_audit.csv")
  )
  minimum_group_n <- project_config$methods$minimum_group_n
  selected_ids <- branch$selected_ids
  covariates <- branch$covariates
  metadata_selected <- stage$metadata2 |>
    dplyr::filter(.data$sample_id %in% selected_ids)
  report_diagnostics <- if (
    !isTRUE(analysis_definition$run_report)
  ) {
    list(
      status = "not_run",
      reason = "report_module_disabled",
      warnings = "",
      model_n = 0L,
      group_1_n = 0L,
      group_2_n = 0L,
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    )
  } else if (nzchar(branch$precheck_reason %||% "")) {
    list(
      status = "not_estimable",
      reason = branch$precheck_reason,
      warnings = "",
      model_n = length(selected_ids),
      group_1_n = sum(
        metadata_selected$group_role == "group_1"
      ),
      group_2_n = sum(
        metadata_selected$group_role == "group_2"
      ),
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    )
  } else {
    design_diagnostics(
      metadata_selected,
      covariates,
      minimum_group_n
    )
  }
  taxonomy_diagnostics <- if (
    !isTRUE(analysis_definition$run_taxonomy)
  ) {
    list(
      status = "not_run",
      reason = "taxonomy_module_disabled",
      warnings = "",
      model_n = 0L,
      group_1_n = 0L,
      group_2_n = 0L,
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    )
  } else if (nzchar(branch$precheck_reason %||% "")) {
    list(
      status = "not_estimable",
      reason = branch$precheck_reason,
      warnings = "",
      model_n = length(intersect(
        selected_ids,
        stage$taxonomy_counts$genus$sample_id %||% character()
      )),
      group_1_n = sum(
        metadata_selected$group_role == "group_1"
      ),
      group_2_n = sum(
        metadata_selected$group_role == "group_2"
      ),
      design_rank = 0L,
      design_columns = 0L,
      residual_df = 0L
    )
  } else {
    design_diagnostics(
      metadata_selected |>
        dplyr::filter(
          .data$sample_id %in%
            stage$taxonomy_counts$genus$sample_id
        ),
      covariates,
      minimum_group_n
    )
  }
  feasibility <- dplyr::bind_rows(
    tibble::tibble(
      module = "report",
      status = report_diagnostics$status,
      reason = report_diagnostics$reason,
      warnings = report_diagnostics$warnings,
      model_n = report_diagnostics$model_n,
      group_1_n = report_diagnostics$group_1_n,
      group_2_n = report_diagnostics$group_2_n,
      design_rank = report_diagnostics$design_rank,
      design_columns = report_diagnostics$design_columns,
      residual_df = report_diagnostics$residual_df
    ),
    tibble::tibble(
      module = "taxonomy",
      status = taxonomy_diagnostics$status,
      reason = taxonomy_diagnostics$reason,
      warnings = taxonomy_diagnostics$warnings,
      model_n = taxonomy_diagnostics$model_n,
      group_1_n = taxonomy_diagnostics$group_1_n,
      group_2_n = taxonomy_diagnostics$group_2_n,
      design_rank = taxonomy_diagnostics$design_rank,
      design_columns = taxonomy_diagnostics$design_columns,
      residual_df = taxonomy_diagnostics$residual_df
    )
  )
  write_csv_safe(
    feasibility,
    file.path(output_dir, "02_model_feasibility.csv")
  )

  report_results <- tibble::tibble()
  alpha_results <- tibble::tibble()
  alpha_data <- tibble::tibble()
  beta <- list(
    permanova = tibble::tibble(),
    dispersion = tibble::tibble(),
    pcoa = tibble::tibble(),
    explained = c(NA_real_, NA_real_)
  )
  composition <- list(
    summary = tibble::tibble(),
    top_taxa = character(),
    plot_data = tibble::tibble()
  )
  da <- list(
    results = empty_da_results(),
    log = tibble::tibble()
  )
  figures <- tibble::tibble()

  if (report_diagnostics$status %in% c(
    "completed",
    "completed_with_warning"
  )) {
    report_results <- run_report_models(
      stage,
      selected_ids,
      covariates,
      minimum_group_n
    )
    figures <- dplyr::bind_rows(
      figures,
      plot_model_effects(
        report_results,
        paste0(
          analysis_definition$aim_label,
          ": report-level adjusted effects"
        ),
        file.path(figure_dir, "report_metric_effects")
      )
    )
  }

  if (taxonomy_diagnostics$status %in% c(
    "completed",
    "completed_with_warning"
  )) {
    taxonomy_ids <- taxonomy_diagnostics$data$sample_id
    alpha <- run_alpha_models(
      stage,
      taxonomy_ids,
      covariates,
      minimum_group_n
    )
    alpha_data <- alpha$data
    alpha_results <- alpha$results
    beta <- run_beta_analysis(
      stage,
      taxonomy_ids,
      covariates,
      minimum_group_n,
      project_config$methods$beta_permutations,
      analysis_definition$random_seed
    )
    composition <- run_composition_analysis(
      stage,
      taxonomy_ids,
      project_config$methods$top_taxa_n
    )
    da <- run_ancombc2_analysis(
      stage,
      taxonomy_ids,
      covariates,
      minimum_group_n,
      project_config$methods$prevalence_cut
    )
    figures <- dplyr::bind_rows(
      figures,
      plot_model_effects(
        alpha_results,
        paste0(
          analysis_definition$aim_label,
          ": alpha-diversity adjusted effects"
        ),
        file.path(figure_dir, "alpha_diversity_effects")
      ),
      plot_pcoa(
        beta,
        analysis_definition$group_1_label,
        analysis_definition$group_2_label,
        paste0(
          analysis_definition$aim_label,
          ": Bray-Curtis PCoA"
        ),
        file.path(figure_dir, "bray_curtis_pcoa")
      ),
      plot_composition(
        composition,
        project_config$methods$top_taxa_n,
        paste0(
          analysis_definition$aim_label,
          ": genus composition"
        ),
        file.path(figure_dir, "top_genus_composition")
      ),
      plot_da_results(
        da$results,
        paste0(
          analysis_definition$aim_label,
          ": ANCOM-BC2"
        ),
        file.path(figure_dir, "ancombc2_effects")
      )
    )
  }

  model_results <- combine_model_results(
    report_results,
    alpha_results,
    beta
  )
  comparison <- if (is.null(main_result)) {
    tibble::tibble()
  } else {
    compare_branch_to_main(
      main_result,
      list(
        report_results = report_results,
        alpha_results = alpha_results,
        beta = beta,
        da = da
      )
    )
  }
  module_statuses <- feasibility$status[
    feasibility$status != "not_run"
  ]
  overall_status <- dplyr::case_when(
    length(module_statuses) == 0L ~ "not_run",
    all(module_statuses == "not_estimable") ~ "not_estimable",
    any(module_statuses == "completed_with_warning") |
      any(module_statuses == "not_estimable") ~
      "completed_with_warning",
    TRUE ~ "completed"
  )
  count_fdr_hits <- function(result_table) {
    if (is.null(result_table) ||
        !"q_value" %in% names(result_table)) {
      return(0L)
    }
    sum(result_table$q_value <= 0.05, na.rm = TRUE)
  }
  run_summary <- tibble::tibble(
    analysis_id = stage$analysis_id,
    aim_id = analysis_definition$aim_id,
    aim_label = analysis_definition$aim_label,
    analysis_role = analysis_definition$analysis_role,
    branch_id = branch$branch_id,
    branch_type = branch$branch_type,
    modified_variable = branch$variable,
    overall_status = overall_status,
    group_1_label = analysis_definition$group_1_label,
    group_2_label = analysis_definition$group_2_label,
    requested_covariates = paste(covariates, collapse = ";"),
    selected_sample_n = length(selected_ids),
    report_model_n = report_diagnostics$model_n,
    taxonomy_model_n = taxonomy_diagnostics$model_n,
    report_status = report_diagnostics$status,
    taxonomy_status = taxonomy_diagnostics$status,
    report_warning = report_diagnostics$warnings,
    taxonomy_warning = taxonomy_diagnostics$warnings,
    report_reason = report_diagnostics$reason,
    taxonomy_reason = taxonomy_diagnostics$reason,
    report_fdr_hits = count_fdr_hits(report_results),
    alpha_fdr_hits = count_fdr_hits(alpha_results),
    da_fdr_hits = count_fdr_hits(da$results),
    permanova_p_value = if (nrow(beta$permanova) > 0L) {
      beta$permanova$p_value[[1]]
    } else {
      NA_real_
    },
    beta_dispersion_p_value = if (
      nrow(beta$dispersion) > 0L
    ) {
      beta$dispersion$p_value[[1]]
    } else {
      NA_real_
    }
  )
  write_csv_safe(
    run_summary,
    file.path(output_dir, "00_run_summary.csv")
  )
  write_csv_safe(
    model_results,
    file.path(output_dir, "03_model_results.csv")
  )
  write_csv_safe(
    da$results,
    file.path(output_dir, "04_da_results.csv")
  )
  write_csv_safe(
    composition$summary,
    file.path(output_dir, "05_composition.csv")
  )
  write_csv_safe(
    comparison,
    file.path(output_dir, "06_comparison_vs_main.csv")
  )
  is_aim_1_or_2 <-
    analysis_definition$aim_id %in% c(1L, 2L)
  report_registry_file <- if (is_aim_1_or_2) {
    "08_report_metric_registry.csv"
  } else {
    "07_report_metric_registry.csv"
  }
  da_log_file <- if (is_aim_1_or_2) {
    "09_da_run_log.csv"
  } else {
    "08_da_run_log.csv"
  }
  figure_manifest_file <- if (is_aim_1_or_2) {
    "10_figure_manifest.csv"
  } else {
    "09_figure_manifest.csv"
  }
  write_csv_safe(
    stage$report_registry,
    file.path(output_dir, report_registry_file)
  )
  write_csv_safe(
    da$log,
    file.path(output_dir, da_log_file)
  )
  write_csv_safe(
    figures,
    file.path(output_dir, figure_manifest_file)
  )
  workbook_sheets <- c(
    "Run Summary" = "00_run_summary.csv",
    "Sample Audit" = "01_sample_audit.csv",
    "Feasibility" = "02_model_feasibility.csv",
    "Model Results" = "03_model_results.csv",
    "DA Results" = "04_da_results.csv",
    "Composition" = "05_composition.csv",
    "Main Comparison" = "06_comparison_vs_main.csv"
  )
  workbook_sheets <- c(
    workbook_sheets,
    "Report Registry" = report_registry_file,
    "DA Log" = da_log_file,
    "Figure Manifest" = figure_manifest_file
  )
  write_workbook_spec(
    output_dir,
    paste(
      analysis_definition$aim_label,
      analysis_definition$analysis_role,
      branch$branch_id,
      sep = " - "
    ),
    workbook_sheets
  )
  result <- list(
    run_summary = run_summary,
    feasibility = feasibility,
    sample_audit = sample_audit,
    report_results = report_results,
    alpha_data = alpha_data,
    alpha_results = alpha_results,
    beta = beta,
    composition = composition,
    da = da,
    comparison = comparison,
    figures = figures,
    output_dir = output_dir
  )
  saveRDS(result, file.path(output_dir, "analysis_result.rds"))
  result
}
