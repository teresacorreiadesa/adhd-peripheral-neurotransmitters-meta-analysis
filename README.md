# Peripheral catecholamines, serotonin, and their metabolites in ADHD: a systematic review and meta-analysis

Code repository for: 
> Correia-de-Sá, T., Amorim, R., Pinto, S., Costa, CFFA., Sousa-Pinto, B., Sampaio-Maia, B., Ferreira-Gomes, J. Peripheral catecholamines, serotonin, and their metabolites in ADHD: a systematic review and meta-analysis. *Translational Psychiatry* (under review).

PROSPERO registration: [CRD42022304458](https://www.crd.york.ac.uk/prospero/display_record.php?RecordID=CRD42022304458)

## Overview

This repository contains the data and R code used in a systematic review and meta-analysis examining peripheral concentrations of dopamine (DA), adrenaline (AD), noradrenaline (NA), serotonin (5-HT), and their metabolites (DOPAC, HVA, 5-HIAA) in children and adolescents with ADHD compared to typically developing controls.

The analysis included 34 studies and 3,207 participants. No consistent group differences were found across any analyte. Extreme methodological heterogeneity (*I*² frequently >80%) was the dominant source of variability. Exploratory subgroup analyses identified signals for decreased blood/serum dopamine, increased plasma adrenaline, and decreased platelet serotonin in ADHD.

## Repository structure

```
.
├── data/
│   └── data_meta-analysis.xlsx      # Extracted data for all analytes
├── scripts/
│   └── meta-analysis_systematic-review.R   # Full analysis script
├── outputs/
│   ├── meta-analysis/
│   │   └── forest-plots/            # Forest plots per analyte + combined
│   ├── sensitivity-analysis/
│   │   ├── influence-analysis/      # Baujat, ES, I², influence plots
│   │   ├── removing-outliers/       # Sensitivity analysis 1: outlier removal
│   │   └── removing-low-quality-studies/   # Sensitivity analysis 2: quality-based exclusion
│   ├── publication-bias/
│   │   ├── funnel-plots/            # Funnel plots (adrenaline, noradrenaline)
│   │   └── eggers-plots/            # Egger's regression plots
│   └── subgroup-analysis/
│       ├── combined_subgroup_analyses.pdf
│       └── sa.tbls.xlsx             # Subgroup analysis results tables
├── renv/                            # renv environment files
├── renv.lock                        # Package lockfile (reproducible environment)
└── LICENSE
```

## Data

`data/data_meta-analysis.xlsx` contains one sheet per analyte (dopamine, adrenaline, noradrenaline, serotonin, DOPAC, HVA, 5-HIAA). Each sheet includes the following columns:

| Column | Description |
|---|---|
| `Study` | Study identifier |
| `n.e.` / `n.c.` | Sample size (ADHD / control group) |
| `mean.e.` / `mean.c.` | Group means |
| `sd.e.` / `sd.c.` | Standard deviations |
| `Sample` | Biological sample type |
| `UrineProtocol` | Urine collection protocol |
| `BloodComponents` | Blood fraction measured |
| `Country` | Country of origin |
| `Sex` | Sex composition of the sample |
| `ADHDtakesMed` | Medication status of the ADHD group |
| `ADHDassess` | ADHD diagnostic method |
| `AssayMethod` | Biochemical assay method |
| `StudyQuality` | Study quality rating |

## Reproducing the analysis

### Requirements

- R 4.5.2
- Package dependencies are managed with [`renv`](https://rstudio.github.io/renv/). All required packages and versions are recorded in `renv.lock`.

Key packages: `meta`, `dmetar`, `metafor`, `tidyverse`, `ggplot2`, `cowplot`, `readxl`, `writexl`, `pdftools`, `magick`, `ggnewscale`, `here`.

### Steps

1. Clone the repository:
   ```bash
   git clone https://github.com/teresacorreiadesa/adhd-peripheral-neurotransmitters-meta-analysis.git
   cd adhd-peripheral-neurotransmitters-meta-analysis
   ```

2. Open R and restore the package environment:
   ```r
   install.packages("renv")
   renv::restore()
   ```

3. Run the analysis script:
   ```r
   source("scripts/meta-analysis_systematic-review.R")
   ```

   All outputs are written automatically to the `outputs/` directory.

> **Note:** Some steps (PDF rendering via `magick` and `pdftools`) may require system-level dependencies ([Poppler](https://poppler.freedesktop.org/), [ImageMagick](https://imagemagick.org/)). Installation instructions vary by OS.

## Citation
 
If you use this code, please cite the paper above. A DOI will be added here upon publication.

## License

This code is released under the [MIT License](LICENSE).

## Contact

Teresa Correia-de-Sá — for data access requests or correspondence regarding the analysis, open an issue or contact via the corresponding author details provided in the manuscript.