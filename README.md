# Concentration of preventable hospital cost in JKN, 2017 to 2024

ARC Working Paper No. 2, version 1 (29 November 2026). ARC Research Center, Health Financing. ARC Working Papers, Volume 1, Issue 1 (Hospital spending).

- Paper page: https://arcinstitute.or.id/working-papers/2/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-002-pph-cost-concentration/releases/tag/v1) (ARC-WP-002-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Hospital admissions for conditions that primary care could in principle prevent or manage absorb a large share of inpatient spending in Indonesia’s national health insurance scheme, Jaminan Kesehatan Nasional (JKN). How to reduce preventable spending depends on where spending is concentrated. The analysis measured how much preventable spending falls on a small share of admissions and identified the leading conditions and sources of spending growth. The analysis also examined whether concentration lies between conditions or between places.

<details><summary>Abstract</summary>

Background. Hospital admissions for conditions that primary care could in principle prevent or manage absorb a large share of inpatient spending in Indonesia’s national health insurance scheme, Jaminan Kesehatan Nasional (JKN). How to reduce preventable spending depends on where spending is concentrated. The analysis measured how much preventable spending falls on a small share of admissions and identified the leading conditions and sources of spending growth. The analysis also examined whether concentration lies between conditions or between places.

Methods. The analysis used the BPJS Kesehatan one per cent household sample of JKN claims, with 2,590,751 members in 2024, weighted to all members. An inpatient admission counted as potentially preventable if the admission diagnosis was on a curated list of 326 three-character International Classification of Diseases (ICD-10) codes. Cost was the verified amount paid. The analysis covered 2017 to 2024 because no inpatient row had an admission diagnosis in 2015 or 2016. The Lorenz curve, Gini coefficient and top shares described concentration. A condition ranking identified leading causes. Decomposition explained growth by volume and unit cost. Gini decomposition located concentration across 8 classifications. Alternative specifications and patient-level aggregation tested the result. The analysis is descriptive.

Findings. Over the period, preventable admissions totalled 31.7 million (weighted) and cost Rp 157.1 trillion. The Gini coefficient for cost per admission was 0.43. The costliest tenth of admissions absorbed 37.0% of spending and the costliest 1 per cent absorbed 12.6%. In 2024, preventable admissions made up 37.5% of all JKN inpatient spending. Chronic conditions carried 65.4% of preventable spending, led by coronary heart disease at 23.2%. Z03, an observation code without a confirmed coronary diagnosis, made up 49.3% of the coronary heart disease category. Of spending growth between 2017 and 2024, 82% came from more admissions and 9% from a higher cost per admission. Differences between disease groups accounted for 47% of the Gini coefficient vs 15% for differences between provinces. The Gini coefficient per patient was 0.54. Across 14 specifications, the Gini coefficient ranged from 0.26 to 0.54.

Interpretation. Preventable inpatient spending is concentrated in costly chronic cardiovascular admissions and grows mainly through more admissions. Concentration follows clinical conditions more closely than provinces. The main finding holds under most alternative definitions, and concentration rises when patients are the unit of analysis. Claims cannot show that primary care would have prevented any single admission, so the spending primary-care investment could avert remains unestimated. Linking inpatient claims to earlier outpatient claims for the same patients is the first step towards estimating avertable spending.

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_pph_cost.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R`, `paper/engine_depth.R`, `paper/engine_depth2.R`, `paper/engine_pph_cost.R`, `paper/export_for_deck.R`, `paper/make_card_bundle.R` point to the code it runs. |
| `code/` | The analysis code (10 scripts in R, Python, with the style files of the render; 15 files in all). |
| `outputs/` | Empty in version 1: no table of this analysis passed the disclosure check below; the withheld tables are listed there. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 97 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `data.table`, `dplyr`, `ggplot2`, `ggrepel`, `gt`, `jsonlite`, `knitr`, `tidyr`, `writexl`); Python 3.
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/engine_pph_cost.R`.
5. The render reads intermediate files written by the analysis steps (`acsc_master.rds`, `pph_cost_aggregates.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_pph_cost.qmd`. The header comment of `report_pph_cost.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`, `paper/engine_depth.R`, `paper/engine_depth2.R`, `paper/engine_pph_cost.R`, `paper/export_for_deck.R`, `paper/make_card_bundle.R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/2/ and update the suppression first.

## Disclosure control in the code

No count of people, claims, episodes or deaths under 10 may reach the paper, and the code enforces the rule each time
the paper is rendered, not only in this version:

- `code/R/sdc.R` is sourced by the number register: a registered count of 1 to 9 prints as "fewer than 10" in the text
  (numbers that are not counts of people, such as medians of days or numbers of checks, are listed in `SDC_KEEP`), and
  `sdc_fold()` folds the categories of a bar chart that hold fewer than 10 into a larger category;
- `paper/disclosure/gate.py` runs after every render (post-render step in `paper/_quarto.yml`). In every table it
  writes a count under 10 as `<10`, a value computed from it as `n<10`, and a further cell as `withheld` where a total
  or another printed number would reveal the hidden count by subtraction; it then stops the render with an error when a
  count under 10 is still written in the text or in a figure label. The phrases it accepts (proportions, category labels,
  definitions) are listed in `paper/disclosure/allow.json`;
- `.github/workflows/disclosure.yml` runs the same gate on every push and pull request (`gate.py --tree .`).

The gate needs Python 3 with `beautifulsoup4` (`pip install -r paper/disclosure/requirements.txt`).

## Disclosure check of the tables

Every table of the analysis was checked before it entered `outputs/`, and anything the check could not verify was left out. A table is kept only when it holds aggregates, with no row-level or person-level column; when every row that carries a number also carries the raw number of people it describes and that number is 10 or more; when every count cell is 10 or more; when no share implies a group of fewer than 10 people; and when no cell can be recovered by subtracting it from a total or from another published number of the paper or of another table.

<details><summary>Tables available on request under the data owner's terms (97)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `deck_data/a_kitagawa_island.csv`
- `deck_data/a_kitagawa_segment.csv`
- `deck_data/a_kitagawa_type.csv`
- `deck_data/acsc_map.csv`
- `deck_data/b_bedday.csv`
- `deck_data/b_bedday_type.csv`
- `deck_data/b_los_cost.csv`
- `deck_data/by_age.csv`
- `deck_data/by_group.csv`
- `deck_data/by_inacbg.csv`
- `deck_data/by_island.csv`
- `deck_data/by_own.csv`
- `deck_data/by_prov.csv`
- `deck_data/by_seg.csv`
- `deck_data/by_sex.csv`
- `deck_data/by_type.csv`
- `deck_data/cat_profile.csv`
- `deck_data/conc_latest.csv`
- `deck_data/conc_overall.csv`
- `deck_data/cond.csv`
- `deck_data/d_group_decomp.csv`
- `deck_data/d_group_yr.csv`
- `deck_data/d_rank_spearman.csv`
- `deck_data/d_rank_stability.csv`
- `deck_data/d_shiftshare.csv`
- `deck_data/dec_summary.csv`
- `deck_data/f0_by_type_sens.csv`
- `deck_data/f0_flow.csv`
- `deck_data/f0_leave_one_out.csv`
- `deck_data/g_decomp.csv`
- `deck_data/gini_yr.csv`
- `deck_data/hicost.csv`
- `deck_data/i_severity.csv`
- `deck_data/i_severity_type.csv`
- `deck_data/i_severity_yr.csv`
- `deck_data/icd_par.csv`
- `deck_data/icd_par_ex.csv`
- `deck_data/l_by_group.csv`
- `deck_data/l_by_type.csv`
- `deck_data/l_dist.csv`
- `deck_data/lorenz_all.csv`
- `deck_data/o_by_group.csv`
- `deck_data/o_by_type.csv`
- `deck_data/o_cat.csv`
- `deck_data/p_concentration.csv`
- `deck_data/p_lorenz.csv`
- `deck_data/p_repeat.csv`
- `deck_data/q_completeness.csv`
- `deck_data/q_unclassified.csv`
- `deck_data/q_weight_influence.csv`
- `deck_data/q_weight_tail.csv`
- `deck_data/quad.csv`
- `deck_data/r_prov_conc.csv`
- `deck_data/r_prov_quadrant.csv`
- `deck_data/s_sensitivity.csv`
- `deck_data/share.csv`
- `deck_data/t1_by_year.csv`
- `deck_data/t1_characteristics.csv`
- `deck_data/type_yr.csv`
- `deck_data/yr_agg.csv`
- `depth/a_kitagawa_island.csv`
- `depth/a_kitagawa_segment.csv`
- `depth/a_kitagawa_type.csv`
- `depth/b_bedday.csv`
- `depth/b_bedday_type.csv`
- `depth/b_los_cost.csv`
- `depth/d_group_decomp.csv`
- `depth/d_group_yr.csv`
- `depth/d_rank_spearman.csv`
- `depth/d_rank_stability.csv`
- `depth/d_shiftshare.csv`
- `depth/f0_by_type_sens.csv`
- `depth/f0_flow.csv`
- `depth/f0_leave_one_out.csv`
- `depth/g_decomp.csv`
- `depth/i_severity.csv`
- `depth/i_severity_type.csv`
- `depth/i_severity_yr.csv`
- `depth/l_by_group.csv`
- `depth/l_by_type.csv`
- `depth/l_dist.csv`
- `depth/o_by_group.csv`
- `depth/o_by_type.csv`
- `depth/o_cat.csv`
- `depth/p_concentration.csv`
- `depth/p_lorenz.csv`
- `depth/p_repeat.csv`
- `depth/q_completeness.csv`
- `depth/q_unclassified.csv`
- `depth/q_weight_influence.csv`
- `depth/q_weight_tail.csv`
- `depth/r_prov_conc.csv`
- `depth/r_prov_quadrant.csv`
- `depth/s_sensitivity.csv`
- `depth/t1_by_year.csv`
- `depth/t1_characteristics.csv`
- `narrative_numbers.csv`

</details>

## How to cite

ARC Research Center, Health Financing (2026). *Concentration of preventable hospital cost in JKN, 2017 to 2024* (ARC Working Paper No. 2, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/2/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
