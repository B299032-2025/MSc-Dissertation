# Analytical methods implemented in code

This document maps the dissertation methods to the executable workflow. Exact
file paths, cohort definitions, thresholds, covariates and random seeds are
defined in `R/config.R`.

## Study design and data scope

The analysis is retrospective and observational. It uses prepared BIOME9
GutDiscovery report records, questionnaire records and processed full-length
V1-V9 16S rRNA taxonomy tables. Raw FASTQ processing, laboratory procedures and
taxonomic assignment are outside the supplied data and code scope.

## Cohorts and evidence hierarchy

- Aim 1: recorded epilepsy versus healthy controls.
- Aim 2: anxiety-related conditions versus healthy controls.
- Aim 3: recorded epilepsy versus anxiety-related conditions.

Strict groups provide the primary inference. Broader groups add predefined
comorbid or symptom-defined cases. The report extension adds eligible strictly
classified epilepsy cases with report data but no usable taxonomy; it is used
only for report outcomes in Aim 1 and Aim 3. These groups remain separate.

Cross-Aim integration interprets the existing Aim estimates and q values
together. It introduces no additional statistical test.

## Data linkage and quality control

`R/functions_data.R` standardises sample identifiers, checks agreement between
metadata and taxonomy manifests, reads inputs as UTF-8 and records all input
files in the provenance audit. Metadata1 supplies numerical BIOME9 report
scores. Metadata2 supplies phenotype, age, sex, treatment and lifestyle data.
Taxonomy manifests link sample codes to processed `.biome9.csv` profiles.

Taxonomy files with fewer than 1,000 classified reads fail. Profiles with 1,000
to 4,999 reads are classified as borderline and are retained in main analyses;
the sequencing-depth sensitivity analysis excludes all profiles below 5,000
reads. Additional flags cover unknown-read proportion, low Shannon diversity,
low observed richness and extreme species dominance. Quality rules are applied
independently of phenotype.

## Outcomes and covariates

The eligible BIOME9 report fields are numerical service outputs beginning with
`Invisible Health Score`. A report field requires at least 80% numeric parsing
among non-missing values, at least three numerical values and at least two
unique numerical values.

Taxonomy outcomes comprise observed richness, Shannon diversity, Simpson
diversity, genus-level Bray-Curtis community composition and genus-specific
differential abundance.

Age is limited to plausible values from 0 to 20 years. Sex is standardised to
Male and Female where possible. The main adjustment set is:

```text
group + age_years + sex_normalized
```

Models use complete cases for the variables in the relevant model. Sample loss
and model feasibility are recorded for every branch.

## Report scores and alpha diversity

Each eligible report score and each alpha-diversity outcome is fitted in a
separate linear model. The group coefficient is group 1 minus group 2. Outputs
include the estimate, 95% confidence interval, p value, complete-case sample
size, model formula, adjusted R-squared, residual sigma and maximum Cook's
distance.

Benjamini-Hochberg false-discovery-rate correction is applied separately to
the report-score family and the three alpha-diversity outcomes within each
analysis. Statistical support requires q < 0.05. A nominal result has p < 0.05
and q >= 0.05 and is not called significant.

## Overall community composition

Genus counts are converted to relative abundance for Bray-Curtis dissimilarity.
PCoA plots display the pairwise distances and are descriptive. PERMANOVA tests
the phenotype term after adjustment for age and sex using 999 permutations and
an analysis-specific fixed seed. The group pseudo-R2 is interpreted as the
proportion of distance variation associated with phenotype in that model, not
as predictive accuracy.

Group dispersion is tested separately with `betadisper` and a seeded
permutation test. PERMANOVA, dispersion and the PCoA plot are interpreted
together.

## Genus-level differential abundance

ANCOM-BC2 receives the raw genus count matrix. Genera must be present in at
least 10% of samples. Models include group, age and sex, use group 2 as the
reference, apply Benjamini-Hochberg adjustment and call ANCOM-BC2 with
`pseudo_sens = FALSE`. Positive log-fold changes mean greater relative
representation in group 1. Mean relative abundances are descriptive and do not
replace the adjusted ANCOM-BC2 estimate.

## Robustness analyses

The workflow adds each of neuter status, broad diet, body shape, activity and
setting separately to the main model. It separately excludes recent
antibiotic use, probiotic-related products, abnormal stool and gastrointestinal
medication. Aim 1 and Aim 3 also assess exclusion of antiseizure medication.
The sequencing-depth analysis excludes profiles below 5,000 classified reads.

`config/robustness_manual_decisions.csv` defines when each branch is attempted
and how it is interpreted. Feasibility checks record complete-case loss, sparse
cells, rank deficiency and analyses that cannot be estimated. Branches are
attempted when both groups retain eligible observations; groups below three and
below six trigger explicit warnings and are treated as exploratory.

Directional stability means retaining the sign of the strict primary effect.
Effects below 75% of the main absolute estimate are labelled attenuated, above
125% strengthened and between these limits similar. Reversal, not estimable and
not run are reported separately. The number of q < 0.05 findings is not used as
a model-quality score.

## Limits of inference

Complete-case analysis can change the analysed population when covariates are
missing. Small groups can produce unstable or non-estimable sensitivity
models. Medication exclusion cannot fully separate treatment, disease severity
and selection. Report scores and taxonomy outcomes are derived from the same
16S profile and are not independent validation. The study does not measure
absolute bacterial load, microbial function, metabolites, causality,
diagnostic accuracy or treatment response.
