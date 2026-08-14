# Expected analytical outputs

A complete run writes all files beneath the selected output directory.

## Run-level files

- `input_file_audit.csv`
- `code_file_audit.csv`
- `package_versions.csv`
- `run_parameters.csv`
- `run_manifest.csv`
- `workbook_manifest.csv`
- `sessionInfo.txt`
- `pipeline_results_index.rds`

## Aim directories

```text
Aim1/
|-- primary_strict/
|-- report_extension/
|-- broader_scope/
|-- review_summary/
`-- scope_comparison/

Aim2/
|-- primary_strict/
|-- broader_scope/
`-- scope_comparison/

Aim3/
|-- primary_strict/
|-- report_extension/
|-- broader_scope/
|-- scope_comparison/
`-- cross_aim_integration/
```

Each taxonomy-capable analysis contains a `main/` directory, a `robustness/`
directory and a `summary/` directory. The report extensions contain report
models and their applicable robustness analyses but no taxonomy outcomes.
`Aim1/review_summary/` is a convenience index assembled from the Aim 1 branch,
scope-comparison and robustness-decision tables; it introduces no new model.

## Analysis content

The generated CSV files cover:

- sample and source-set audit tables;
- model-feasibility and complete-case records;
- report-score and alpha-diversity models;
- Bray-Curtis PERMANOVA and dispersion tests;
- PCoA coordinates and plotting data;
- genus composition summaries;
- ANCOM-BC2 differential-abundance results and run logs;
- one-at-a-time covariate and exclusion analyses;
- comparisons with the strict primary analysis;
- analysis sample registries and decision audits; and
- descriptive Cross-Aim classification tables.

Figures are written as 300-dpi PNG and vector PDF files. Workbooks are built
from the canonical CSV tables and provide formatted views for review. Relative
paths are used in all manifests so that the output directory can be moved.
