# Analytical data dictionary

The source files are confidential. This dictionary describes the variables used
by the analysis without disclosing client-level values.

## Input identifiers and source fields

| Variable | Source | Analytical role |
|---|---|---|
| `Sample ID` | Metadata1 | Report-record sample identifier |
| `Serial Number` | Metadata2 | Questionnaire sample identifier |
| `sampleID` | Taxonomy manifest | Taxonomy sample identifier |
| taxonomy filename | Taxonomy manifest | Links a sample to its processed `.biome9.csv` profile |
| batch | Taxonomy manifest | Identifies the taxonomy source batch |
| `Created` | Metadata2 | Questionnaire date used when deriving age from a birth date |
| `Age` | Metadata2 | Numeric age or possible birth date |
| `Sex` | Metadata2 | Recorded sex, standardised for modelling |
| report fields | Metadata1 | Numerical BIOME9 service outputs beginning with `Invisible Health Score` |
| illness and symptom fields | Metadata2 | Rule-based phenotype classification |
| medication, supplement and stool fields | Metadata2 | Healthy-control restrictions and exclusion analyses |
| diet, neuter, body shape, activity and setting fields | Metadata2 | One-at-a-time covariate analyses |

## Derived analytical variables

| Variable | Definition |
|---|---|
| `sample_id` | Standardised six-character sample code |
| `group` | Analysis-specific phenotype: Epilepsy, Anxiety or Healthy |
| `age_years` | Age from 0 to 20 years, derived from numeric age or birth date and rounded to three decimals |
| `sex_normalized` | Standardised sex label used by the models |
| `neuter_status` | Standardised neuter category |
| `diet_broad` | Mixed, raw, dry, wet, home-prepared/fresh or other |
| `body_shape_numeric` | Numeric body-shape value when parseable |
| `activity_normalized` | Standardised activity category |
| `setting_normalized` | Standardised living-setting category |
| `antibiotic_flag` | Recent antibiotic exposure indicator |
| `probiotic_flag` | Probiotic-related product indicator |
| `abnormal_stool_flag` | Indicator derived from the predefined stool-score rule |
| `gi_medication_flag` | Gastrointestinal-medication indicator |
| `antiepileptic_flag` | Antiseizure-medication indicator |
| `observed` | Number of detected genera in the processed profile |
| `shannon` | Shannon alpha-diversity index |
| `simpson` | Simpson alpha-diversity index |

## Core result variables

| Variable | Meaning |
|---|---|
| `estimate` | Group 1 minus group 2 adjusted difference for linear models |
| `conf_low`, `conf_high` | 95% confidence interval limits |
| `p_value` | Unadjusted statistical-test p value |
| `q_value` | Benjamini-Hochberg adjusted p value within the stated outcome family |
| `model_status` | Estimable, warning or not-estimable status |
| `complete_case_n` | Number of observations used by the fitted model |
| `group_r2` | PERMANOVA pseudo-R2 for phenotype |
| `lfc` | ANCOM-BC2 adjusted log-fold change; positive means higher in group 1 |
| `prevalence` | Proportion of samples in which the genus is present |
| `conclusion` | Rule-based summary of statistical support and direction |

The complete column-level output schema is preserved in the generated CSV
files. Input aliases and exact file assignments are defined in `R/config.R` and
the parsing functions in `R/functions_data.R`.
