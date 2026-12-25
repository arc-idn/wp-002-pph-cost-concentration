# Concentration of preventable hospital cost in JKN, 2017 to 2024

ARC Working Paper No. 2, version 8 (25 December 2026). ARC Research Center, Health Financing. ARC Working Papers, Volume 1, No. 1 (Health financing).

- Paper page, with the full text and the PDF: https://arcinstitute.or.id/working-papers/2/
- DOI: https://doi.org/10.68948/arc-idn.rp.4btx38
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`), Open Sans under its own licence (`paper/style/fonts/OFL.txt`)

This version replaces all earlier versions; the first was published on 29 November 2026. INA-PPH, version 2, with 281 codes, replaces a list of 326 codes, and admissions count by main diagnosis in place of admission diagnosis. Preventable admissions accounted for 48.2% of inpatient spending in 2024; the earlier versions reported 37.5%. The earlier versions also overstated the part of inequality between types of facility ownership.

## Abstract

Background. Conditions primary care could in principle prevent or manage account for substantial inpatient spending in Indonesia’s national health insurance scheme, Jaminan Kesehatan Nasional (JKN). Reducing preventable spending depends on where spending is concentrated.

Methods. We analysed BPJS Kesehatan’s one per cent household sample of JKN claims (2,590,751 members in 2024) from 2017 to 2024, weighted to all members. Indonesia’s 281-code list of potentially preventable hospitalisations (INA-PPH) defined the cohort by main diagnosis, with admission diagnosis for comparison. Cost was the verified amount paid. Descriptive methods included Lorenz curves, Gini coefficients, top shares, condition rankings, spending growth decomposition and Gini decomposition across 8 classifications. Group comparisons were standardised for age and sex.

Findings. Overall, 42.0 million weighted preventable admissions cost Rp 199.4 trillion. In 2024, the preventable share of JKN inpatient spending was 48.2% by main diagnosis vs 32.9% by admission diagnosis because many admission codes recorded symptoms or observation. The cost Gini coefficient was 0.55 per patient vs 0.42 per admission. The costliest tenth of admissions accounted for 36.2% of preventable spending vs 12.8% for the costliest 1 per cent. Chronic conditions accounted for 64.3%, led by coronary heart disease (12.8%). From 2017 to 2024, more admissions accounted for 87% of spending growth vs 6% from higher cost per admission. Differences between disease groups accounted for 56% of the Gini coefficient vs 16% between provinces. Gini estimates were 0.25 to 0.55 across 14 specifications.

Interpretation. Spending concentrates in costly admissions, led by chronic cardiovascular conditions. Concentration persists under most alternative definitions and both diagnosis fields. Screening by admission diagnosis, which often records symptoms in place of disease, would have missed 43% of the preventable spending counted by main diagnosis in 2024. Claims cannot establish whether primary care would have prevented any admission or estimate spending primary care investment could avert.

## What is in the repository

This working paper is published as an open repository: the text and the code that produces every number in it are here, so that anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. See `CONTRIBUTING.md`.

| Path | Contents |
|---|---|
| `paper/pph_cost_concentration_paper.qmd`, `paper/sections/` | The text of the paper and its supplement, in Quarto |
| `paper/engine_pph_cost.R` | Reads the claims, defines the cohort, computes the main results |
| `paper/engine_depth.R`, `paper/engine_depth2.R` | Sensitivity, decomposition, patient, length of stay, severity and province analyses |
| `paper/engine_adjust.R` | Standardisation for age and sex |
| `paper/R/` | Loads the results, draws the figures and writes the numbers in the text |
| `paper/style/` | The page style |

No data and no result table are in the repository.

## Data access

The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care and hospital claims. BPJS Kesehatan releases the data to approved researchers through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or on a written request with a research proposal to its public information office (PPID). ARC cannot share the files.

## How to reproduce the paper

1. Load the regular sample into a PostgreSQL database, in a schema named `reguler`.
2. Copy `.env.example` to `paper/.Renviron` and fill in the settings. `ARC_LOCAL` names a closed folder for the rows of single admissions; keep that folder out of any shared or synchronised place.
3. Install R (4.6 was used) with `bit64`, `data.table`, `DBI`, `digest`, `dplyr`, `forcats`, `ggplot2`, `ggrepel`, `gt`, `jsonlite`, `knitr`, `patchwork`, `RPostgres`, `scales`, `stringr`, `svglite`, `systemfonts`, `tidyr` and `writexl`, and Quarto 1.4 or later.
4. The list of conditions is INA-PPH, version 2, with 281 codes. `engine_pph_cost.R` reads the list from `ina_pph_v2_codes.csv` and stops when the file differs from the one used. The supplement of the paper lists every code with its condition, disease group and type; ask for the file in an issue.
5. From `paper/`, run in this order:

```
ARC_VARIANT=main Rscript engine_pph_cost.R
ARC_VARIANT=admdx Rscript engine_pph_cost.R
Rscript engine_depth.R
Rscript engine_depth2.R
Rscript engine_adjust.R
quarto render pph_cost_concentration_paper.qmd --cache-refresh
```

The first run counts by main diagnosis, the definition of the paper. The second run counts the same codes by admission diagnosis and feeds one comparison table.

## How to cite

ARC Research Center, Health Financing. (2026). *Concentration of preventable hospital cost in JKN, 2017 to 2024* (ARC Working Paper No. 2, version 8). ARC Institute. https://doi.org/10.68948/arc-idn.rp.4btx38

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.
