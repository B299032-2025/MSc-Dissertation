# Research data management and data availability

## Record keeping, storage and archiving

Source data, analysis-ready inputs, R code, analytical decisions, outputs and
manuscript files are stored separately. Unchanged source files form the project
archive. Project materials are maintained in controlled institutional storage
used by the supervisory group.

Decision records document source linkage, phenotype classification, repeated
dog resolution, taxonomy quality control, variable coding and cohort
membership. Every analysis records its sample list, feasibility checks,
warnings, statistical results and run information. Fixed random seeds are used
for permutation procedures.

## Confidentiality

The project uses anonymised BIOME9 service data governed by client
confidentiality and the university-BIOME9 collaboration. The analysis uses
sample codes rather than owner identities. Client questionnaires, complete
taxonomy tables, analysis-ready sample-level data and proprietary algorithm
details cannot be placed in a public repository.

Raw FASTQ files were not supplied. Laboratory processing, raw read processing
and taxonomic assignment are outside the computational reproduction scope.

## Public repository contents

The public repository contains:

- the four analytical R scripts;
- the non-confidential robustness decision registry;
- package and environment specifications;
- input schemas and the analytical data dictionary;
- the run and verification instructions; and
- non-data unit and smoke tests.

The `.gitignore` excludes raw inputs, generated results, RDS objects and local
package libraries. Generated sample-audit files may contain sample identifiers
and must remain in controlled storage unless disclosure is approved.

## Data availability statement

GitHub provides code and non-confidential documentation but no BIOME9 client
data. Exact numerical reproduction requires authorised access to the same
analysis-ready inputs. Data requests should be directed to BIOME9 and remain
subject to approval, data ownership, proprietary methods and client
confidentiality.
