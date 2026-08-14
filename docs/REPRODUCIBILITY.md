# Reproducibility and verification protocol

## Full-run requirements

A valid complete run must:

1. start from a clean repository checkout;
2. restore the package environment recorded in `renv.lock`;
3. use the authorised input bundle documented in `inputs/README.md`;
4. pass `scripts/preflight.R`;
5. write to a new or empty output directory;
6. include all robustness analyses;
7. generate all required Aim 1, Aim 2 and Aim 3 analyses in the same run;
8. retain the provenance, status and session-information files; and
9. compare the canonical CSV outputs with the validated dissertation results.

The pipeline refuses a non-empty output directory. This prevents files from
separate runs being combined and ensures that Cross-Aim integration uses only
results generated together.

## Provenance record

`input_file_audit.csv` records the relative path, object type, size and SHA-256
hash of every input file or taxonomy directory. Directory hashes are computed
from sorted relative filenames, sizes and file hashes.

`code_file_audit.csv` covers:

- `R/config.R`;
- `R/functions_data.R`;
- `R/functions_analysis.R`;
- `R/run_project.R`; and
- `config/robustness_manual_decisions.csv`.

`run_parameters.csv`, `package_versions.csv` and `sessionInfo.txt` describe the
execution environment. `run_manifest.csv` records status and elapsed time for
each requested analysis.

## Canonical outputs

CSV files are the canonical analytical results because they are transparent
and software-independent. RDS files retain structured R objects for authorised
secondary inspection. PNG and PDF figures are created from the same analysis
objects. XLSX workbooks are formatted views built from the canonical CSV files
and listed in `workbook_manifest.csv`.

## Comparison policy

`scripts/compare_results.R` compares all canonical Aim-level CSV files. It
checks file presence, column names and order, row counts, text values and
numeric values using an explicit tolerance. It reports the maximum numerical
difference for each file. Figure and workbook manifests are excluded because
their paths and file metadata are not analytical results. The derived Aim 1
review-summary directory is also excluded because it is assembled from the
canonical branch and scope-comparison tables and introduces no new analysis.

The comparison covers sample counts and identifiers, feasibility and model
status, model formulas, estimates, confidence information, p and q values,
PERMANOVA and dispersion results, ANCOM-BC2 results, robustness classifications
and Cross-Aim classifications.

Exact binary equality is not required for PDF, PNG, XLSX or RDS files because
embedded metadata and compression may differ. Every canonical CSV difference
must be investigated before analytical agreement is declared.

## Verification command

```powershell
Rscript scripts/compare_results.R `
  --reference=C:/path/to/validated-dissertation-results `
  --candidate=results/dissertation-run `
  --tolerance=1e-8
```

The completed submission-run evidence is recorded in `docs/VERIFICATION.md`.
