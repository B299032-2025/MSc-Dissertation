# Verification record

The submitted workflow was executed on 14 August 2026 from an empty output
directory with all three Aims, all configured robustness analyses, workbook
generation and Cross-Aim integration enabled.

## Command

```powershell
Rscript R/run_project.R `
  --aim=all `
  --input-root=.. `
  --output-dir=rerun `
  --skip-robustness=false `
  --build-workbooks=true `
  --cross-aim=auto
```

## Outcome

- The process completed with exit code 0.
- All eight requested analysis sets were completed; six recorded expected
  feasibility warnings and none failed.
- Aim 1, Aim 2 and Aim 3 were generated in the same run.
- The run created all configured scope comparisons, the Aim 1 review summary,
  Cross-Aim integration and 95 formatted workbooks.
- All 805 canonical analysis CSV files matched the validated dissertation
  results at a numerical tolerance of 1e-8.
- The comparison report contained no missing file, schema, text or numerical
  discrepancies among canonical outputs.

The comparison follows `docs/REPRODUCIBILITY.md`: figure and workbook manifests
and the derived Aim 1 review-summary directory are not canonical analytical
results and are excluded from the equality test.
