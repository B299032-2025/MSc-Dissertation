project_config <- list(
  analysis_id = "dissertation-submission",
  report_metric_start = "Invisible Health Score",
  main_covariates = c("age_years", "sex_normalized"),
  extended_covariates = c(
    "neuter_status",
    "diet_broad",
    "body_shape_numeric",
    "activity",
    "setting"
  ),
  methods = list(
    taxonomy_rank = "genus",
    prevalence_cut = 0.10,
    top_taxa_n = 20L,
    beta_permutations = 999L,
    # A sensitivity branch is attempted whenever both phenotype groups
    # remain represented. Very small groups are warned, not pre-emptively
    # suppressed; rank/package failures are recorded transparently.
    minimum_group_n = 1L,
    report_numeric_parse_fraction = 0.80,
    report_minimum_nonmissing_n = 3L
  ),
  source_sets = list(
    healthy = list(
      metadata1 = "inputs/healthy/healthy-metadata1.csv",
      metadata2 = "inputs/healthy/healthy-metadata2.csv",
      taxonomy_manifest = "inputs/healthy/healthy-taxonomy_manifest.csv",
      taxonomy = list(
        type = "zip",
        path = "inputs/healthy/healthy-taxonomy.zip"
      )
    ),
    healthy_no_borderline = list(
      metadata1 = paste0(
        "inputs/exclude borderline/healthy/",
        "healthy-no_borderline-metadata1.csv"
      ),
      metadata2 = paste0(
        "inputs/exclude borderline/healthy/",
        "healthy-no_borderline-metadata2.csv"
      ),
      taxonomy_manifest = paste0(
        "inputs/exclude borderline/healthy/",
        "healthy-no_borderline-taxonomy_manifest.csv"
      ),
      taxonomy = list(
        type = "zip",
        path = paste0(
          "inputs/exclude borderline/healthy/",
          "healthy-no_borderline-taxonomy.zip"
        )
      )
    ),
    epilepsy_strict = list(
      metadata1 = paste0(
        "inputs/Aim1/sample_set_1.1/",
        "epilepsy_all three strict_metadata1.csv"
      ),
      metadata2 = paste0(
        "inputs/Aim1/sample_set_1.1/",
        "epilepsy_all three strict_metadata2.csv"
      ),
      taxonomy_manifest = paste0(
        "inputs/Aim1/sample_set_1.1/",
        "epilepsy_all three strict_taxonomy manifest.csv"
      ),
      taxonomy = list(
        type = "directory",
        path = paste0(
          "inputs/Aim1/sample_set_1.1/",
          "epilepsy-all three strict_taxonomy"
        )
      )
    ),
    epilepsy_report_extension = list(
      metadata1 = paste0(
        "inputs/Aim1/sample_set_1.2/",
        "epilepsy-non all three strict-metadata1.csv"
      ),
      metadata2 = paste0(
        "inputs/Aim1/sample_set_1.2/",
        "epilepsy-non all three strict-metadata2.csv"
      ),
      taxonomy_manifest = NULL,
      taxonomy = NULL
    ),
    epilepsy_loose = list(
      metadata1 = paste0(
        "inputs/Aim1/sample_set_1.3/",
        "epilepsy-all three loose_metadata1.csv"
      ),
      metadata2 = paste0(
        "inputs/Aim1/sample_set_1.3/",
        "epilepsy-all three loose_metadata2.csv"
      ),
      taxonomy_manifest = paste0(
        "inputs/Aim1/sample_set_1.3/",
        "epilepsy-all three loose_taxonomy manifest.csv"
      ),
      taxonomy = list(
        type = "directory",
        path = paste0(
          "inputs/Aim1/sample_set_1.3/",
          "epilepsy-all three loose_taxonomy"
        )
      )
    ),
    anxiety_strict = list(
      metadata1 = paste0(
        "inputs/Aim2/sample_set_2.1/",
        "anxiety-all three strict_metadata1.csv"
      ),
      metadata2 = paste0(
        "inputs/Aim2/sample_set_2.1/",
        "anxiety-all three strict_metadata2.csv"
      ),
      taxonomy_manifest = paste0(
        "inputs/Aim2/sample_set_2.1/",
        "anxiety-all three strict_taxonomy manifest.csv"
      ),
      taxonomy = list(
        type = "directory",
        path = paste0(
          "inputs/Aim2/sample_set_2.1/",
          "anxiety-all three strict_taxonomy"
        )
      )
    ),
    anxiety_loose = list(
      metadata1 = paste0(
        "inputs/Aim2/sample_set_2.3/",
        "anxiety-all three loose_metadata1.csv"
      ),
      metadata2 = paste0(
        "inputs/Aim2/sample_set_2.3/",
        "anxiety-all three loose_metadata2.csv"
      ),
      taxonomy_manifest = paste0(
        "inputs/Aim2/sample_set_2.3/",
        "anxiety-all three loose_taxonomy manifest.csv"
      ),
      taxonomy = list(
        type = "zip",
        path = paste0(
          "inputs/Aim2/sample_set_2.3/",
          "anxiety-all three loose_taxonomy.zip"
        )
      )
    ),
    anxiety_loose_no_borderline = list(
      metadata1 = paste0(
        "inputs/exclude borderline/",
        "anxiety-related behavioural/2.3/",
        "anxiety_all three loose_metadata1.csv"
      ),
      metadata2 = paste0(
        "inputs/exclude borderline/",
        "anxiety-related behavioural/2.3/",
        "anxiety_all three loose_metadata2.csv"
      ),
      taxonomy_manifest = paste0(
        "inputs/exclude borderline/",
        "anxiety-related behavioural/2.3/",
        "anxiety_all three loose_taxonomy manifest.csv"
      ),
      taxonomy = list(
        type = "zip",
        path = paste0(
          "inputs/exclude borderline/",
          "anxiety-related behavioural/2.3/",
          "anxiety_all three loose_taxonomy.zip"
        )
      )
    )
  ),
  analyses = list(
    aim1_primary = list(
      aim_id = 1L,
      aim_label = "Epilepsy vs Healthy",
      analysis_role = "primary_strict",
      group_1_label = "Epilepsy",
      group_2_label = "Healthy",
      group_1_sets = c("epilepsy_strict"),
      group_2_sets = c("healthy"),
      run_report = TRUE,
      run_taxonomy = TRUE,
      random_seed = 1401L
    ),
    aim1_report_extension = list(
      aim_id = 1L,
      aim_label = "Epilepsy vs Healthy",
      analysis_role = "report_extension",
      group_1_label = "Epilepsy",
      group_2_label = "Healthy",
      group_1_sets = c(
        "epilepsy_strict",
        "epilepsy_report_extension"
      ),
      group_2_sets = c("healthy"),
      run_report = TRUE,
      run_taxonomy = FALSE,
      comparison_reference = "aim1_primary",
      random_seed = 1401L
    ),
    aim1_broader = list(
      aim_id = 1L,
      aim_label = "Epilepsy vs Healthy",
      analysis_role = "broader_scope",
      group_1_label = "Epilepsy",
      group_2_label = "Healthy",
      group_1_sets = c("epilepsy_strict", "epilepsy_loose"),
      group_2_sets = c("healthy"),
      taxonomy_set_order = c(
        "epilepsy_strict",
        "healthy",
        "epilepsy_loose"
      ),
      run_report = TRUE,
      run_taxonomy = TRUE,
      comparison_reference = "aim1_primary",
      random_seed = 1403L
    ),
    aim2_primary = list(
      aim_id = 2L,
      aim_label = "Anxiety vs Healthy",
      analysis_role = "primary_strict",
      group_1_label = "Anxiety",
      group_2_label = "Healthy",
      group_1_sets = c("anxiety_strict"),
      group_2_sets = c("healthy"),
      run_report = TRUE,
      run_taxonomy = TRUE,
      random_seed = 2401L
    ),
    aim2_broader = list(
      aim_id = 2L,
      aim_label = "Anxiety vs Healthy",
      analysis_role = "broader_scope",
      group_1_label = "Anxiety",
      group_2_label = "Healthy",
      group_1_sets = c("anxiety_strict", "anxiety_loose"),
      group_2_sets = c("healthy"),
      taxonomy_set_order = c(
        "anxiety_strict",
        "healthy",
        "anxiety_loose"
      ),
      run_report = TRUE,
      run_taxonomy = TRUE,
      comparison_reference = "aim2_primary",
      random_seed = 2403L
    ),
    aim3_primary = list(
      aim_id = 3L,
      aim_label = "Epilepsy vs Anxiety",
      analysis_role = "primary_strict",
      group_1_label = "Epilepsy",
      group_2_label = "Anxiety",
      group_1_sets = c("epilepsy_strict"),
      group_2_sets = c("anxiety_strict"),
      run_report = TRUE,
      run_taxonomy = TRUE,
      random_seed = 3401L
    ),
    aim3_report_extension = list(
      aim_id = 3L,
      aim_label = "Epilepsy vs Anxiety",
      analysis_role = "report_extension",
      group_1_label = "Epilepsy",
      group_2_label = "Anxiety",
      group_1_sets = c(
        "epilepsy_strict",
        "epilepsy_report_extension"
      ),
      group_2_sets = c("anxiety_strict"),
      run_report = TRUE,
      run_taxonomy = FALSE,
      comparison_reference = "aim3_primary",
      random_seed = 3401L
    ),
    aim3_broader = list(
      aim_id = 3L,
      aim_label = "Epilepsy vs Anxiety",
      analysis_role = "broader_scope",
      group_1_label = "Epilepsy",
      group_2_label = "Anxiety",
      group_1_sets = c("epilepsy_strict", "epilepsy_loose"),
      group_2_sets = c("anxiety_strict", "anxiety_loose"),
      taxonomy_set_order = c(
        "epilepsy_strict",
        "anxiety_strict",
        "epilepsy_loose",
        "anxiety_loose"
      ),
      run_report = TRUE,
      run_taxonomy = TRUE,
      comparison_reference = "aim3_primary",
      random_seed = 3403L
    )
  ),
  exclusion_variables = list(
    `1` = c(
      "antibiotics_flag",
      "probiotic_related_flag",
      "abnormal_stool_flag",
      "GI_medication_flag",
      "antiepileptic_medication_flag"
    ),
    `2` = c(
      "antibiotics_flag",
      "probiotic_related_flag",
      "abnormal_stool_flag",
      "GI_medication_flag"
    ),
    `3` = c(
      "antibiotics_flag",
      "probiotic_related_flag",
      "abnormal_stool_flag",
      "GI_medication_flag",
      "antiepileptic_medication_flag"
    )
  ),
  borderline_read_qc = list(
    branch_id = "exclude_borderline_reads",
    branch_type = "sample_quality_exclusion_sensitivity",
    variable = "borderline_read_qc",
    source_replacements = c(
      healthy = "healthy_no_borderline",
      anxiety_loose = "anxiety_loose_no_borderline"
    ),
    selection_reason = "excluded_borderline_read_sample"
  ),
  robustness_decision_file =
    "config/robustness_manual_decisions.csv"
)
