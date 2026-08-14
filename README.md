# Real World Evaluation of Canine Gut Microbiome Associations with Epilepsy and Anxiety Related Phenotypes

This repository contains the documented R workflow used for the dissertation
analysis of routinely collected BIOME9 canine microbiome data. The workflow
links report, questionnaire and full-length 16S rRNA taxonomy inputs; constructs
the predefined cohorts; applies taxonomy quality control; fits the statistical
models; performs robustness analyses; and creates the analytical tables,
figures and workbooks.

## Research aims

- Aim 1 compares dogs with recorded epilepsy with healthy controls.
- Aim 2 compares dogs with anxiety-related conditions with healthy controls.
- Aim 3 directly compares epilepsy with anxiety-related conditions and then
  integrates the three comparisons descriptively.

Strict groups determine the primary conclusions. Broader groups assess wider
predefined phenotype definitions. The report extension adds eligible strict
epilepsy cases with report data but no usable taxonomy and is used only for
report analyses involving epilepsy. Robustness analyses test one analytical
change at a time. Cross-Aim integration reuses existing estimates and q values;
it is not a new statistical test.

## Repository structure

```text
.
|-- R/
|   |-- config.R
|   |-- functions_data.R
|   |-- functions_analysis.R
|   `-- run_project.R
|-- config/
|   `-- robustness_manual_decisions.csv
|-- docs/
|   |-- DATA_DICTIONARY.md
|   |-- DATA_MANAGEMENT.md
|   |-- EXPECTED_OUTPUTS.md
|   |-- METHODS.md
|   |-- REPRODUCIBILITY.md
|   `-- VERIFICATION.md
|-- inputs/
|   `-- README.md
|-- scripts/
|   |-- compare_results.R
|   `-- preflight.R
|-- tests/
|   `-- run_tests.R
|-- renv.lock
`-- README.md
```

The four files in `R/` contain the complete analytical workflow. Files in
`scripts/` provide validation utilities and do not define additional analyses.

## Software environment

The submitted analysis uses R 4.6.0. Exact package versions are recorded in
`renv.lock`, including ANCOMBC 2.14.0, vegan 2.7.5 and phyloseq 1.56.0.

Restore the environment from a clean checkout:

```r
install.packages("renv")
renv::restore()
```

## Input data

The BIOME9 client data are confidential and are not included in this public
repository. An authorised input bundle must follow the structure described in
`inputs/README.md`. `R/config.R` defines every required source file and analysis
role. `docs/DATA_DICTIONARY.md` defines the analytical variables.

Run the input and environment checks without fitting models:

```powershell
Rscript scripts/preflight.R --input-root=C:/path/to/data-bundle
```

Run the non-data unit and smoke tests:

```powershell
Rscript tests/run_tests.R
```

## Reproduce all three aims

The output directory must be new or empty. The pipeline refuses to mix files
from separate runs.

```powershell
Rscript R/run_project.R `
  --aim=all `
  --input-root=C:/path/to/data-bundle `
  --output-dir=results/dissertation-run `
  --skip-robustness=false `
  --build-workbooks=true `
  --cross-aim=auto
```

For Linux or macOS, use the same arguments on one line or with shell line
continuations. `--skip-robustness=true` must not be used for the dissertation
analysis.

An individual Aim may be run for diagnostic purposes:

```powershell
Rscript R/run_project.R --aim=1 --output-dir=results/aim1-check
```

Cross-Aim integration is generated only when all required Aim 1, Aim 2 and
Aim 3 analyses complete in the same run.

## Analytical outputs

Each full run produces:

- input and code SHA-256 audit tables;
- package versions, run parameters and `sessionInfo.txt`;
- an analysis status and elapsed-time manifest;
- sample, feasibility, model, diversity, PERMANOVA, dispersion, ANCOM-BC2,
  composition and robustness tables;
- 300-dpi PNG and vector PDF figures;
- formatted XLSX workbooks created from the canonical CSV results;
- descriptive Cross-Aim integration generated from the same run.

CSV files are the canonical machine-readable results. See
`docs/EXPECTED_OUTPUTS.md` for the directory and file contract.

## Verify analytical agreement

After a clean run, compare the canonical Aim-level CSV files with the validated
dissertation results:

```powershell
Rscript scripts/compare_results.R `
  --reference=C:/path/to/validated-dissertation-results `
  --candidate=results/dissertation-run `
  --tolerance=1e-8
```

The comparison reports missing files, schema changes, text differences and the
maximum numeric difference. Binary equality is not required for PDF, PNG, XLSX
or RDS files because metadata and compression may differ.

The submitted workflow completed a clean full-data run and all 805 canonical
analysis CSV files matched the validated dissertation results within a numeric
tolerance of 1e-8. The verification record is in `docs/VERIFICATION.md`.

## Interpretation

The group coefficient is the first named group minus the second. Statistical
support requires Benjamini-Hochberg q < 0.05 within the relevant outcome family.
A nominal p < 0.05 with q >= 0.05 is not described as significant. Report
scores are BIOME9 numerical outputs, not direct physiological measurements.
16S genus effects describe relative composition and not absolute bacterial
cell counts. The observational cross-sectional design supports association,
not causation or diagnostic performance.

## Confidentiality and data availability

The repository provides code and non-confidential documentation only. Client
questionnaires, complete taxonomy tables, analysis-ready sample-level data and
proprietary algorithm details cannot be released publicly. Exact numerical
reproduction requires authorised access to the same analysis-ready inputs.
Requests remain subject to BIOME9 approval, data ownership, proprietary methods
and client confidentiality. See `docs/DATA_MANAGEMENT.md`.
