# Private input-data bundle

Raw data are intentionally absent from the public repository. Place the
authorised data bundle here, or pass `--input-root` pointing to a directory that
contains this `inputs` structure.

Required top-level folders:

```text
inputs/
|-- healthy/
|-- Aim1/
|   |-- sample_set_1.1/
|   |-- sample_set_1.2/
|   `-- sample_set_1.3/
|-- Aim2/
|   |-- sample_set_2.1/
|   `-- sample_set_2.3/
`-- exclude borderline/
    |-- healthy/
    `-- anxiety-related behavioural/2.3/
```

Each taxonomy-enabled source set requires:

- a metadata1 CSV containing `Sample ID` and the report columns;
- a metadata2 CSV containing `Serial Number`, `Created`, `Sex` and `Age`;
- a taxonomy manifest containing `sampleID`, a taxonomy filename column and a
  batch column;
- either a taxonomy directory or ZIP archive containing the referenced
  `.biome9.csv` files.

Report-only extension sets require metadata1 and metadata2 but no taxonomy
files. Exact filenames and source-set roles are defined in `R/config.R`.

Before running models:

```powershell
Rscript scripts/preflight.R --input-root=C:/path/to/data-bundle
```

Do not rename input files without updating `R/config.R`, and do not commit raw
data until public release has been formally approved.

