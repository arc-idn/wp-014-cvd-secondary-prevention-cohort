# Survival After a First Acute Cardiovascular Admission, 2015-2024

ARC Working Paper No. 14, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/14/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-014-cvd-secondary-prevention-cohort/releases/tag/v1) (ARC-WP-014-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Cardiovascular disease is the leading cause of death worldwide, and ischaemic heart disease and stroke account for most of the burden (Roth et al., 2020). Secondary prevention after a first acute admission depends on follow-up after discharge. Little is known from JKN claims about how long patients survive after a first acute cardiovascular admission, how often patients are seen again, or whether visits in the first year go with later survival. The study asked six research questions and used claims from the national insurance scheme Jaminan Kesehatan Nasional (JKN) to follow patients after a first acute cardiovascular admission.

<details><summary>Abstract</summary>

Background. Cardiovascular disease is the leading cause of death worldwide, and ischaemic heart disease and stroke account for most of the burden (Roth et al., 2020). Secondary prevention after a first acute admission depends on follow-up after discharge. Little is known from JKN claims about how long patients survive after a first acute cardiovascular admission, how often patients are seen again, or whether visits in the first year go with later survival. The study asked six research questions and used claims from the national insurance scheme Jaminan Kesehatan Nasional (JKN) to follow patients after a first acute cardiovascular admission.

Methods. The study used hospital claims, the membership file and primary-care claims for 2015 to 2024 from the regular 1% household sample of the BPJS Kesehatan Sample Data. The cohort holds 41,636 patients whose first inpatient admission had a primary diagnosis of acute myocardial infarction, acute stroke or heart failure. Follow-up ran from discharge to death or the end of 2024. The analysis estimated Kaplan-Meier survival, counted visits in the first year and used a landmark at one year to compare first-year visits with later survival. The analysis also estimated Cox hazard ratios of death and readmission with the tier of visits fixed and with the tier of each year, and projected outcomes over ten years in a microsimulation. The descriptive, unweighted analysis tested eight hypotheses by describing the sample.

Findings. Of the patients, 74.5% were alive one year after discharge and 50.6% five years after discharge. Of the deaths, 31.8% occurred in hospital at the first admission. Five-year survival was 58.2% after myocardial infarction, 51.3% after stroke and 43.8% after heart failure. In the first year after discharge, 65.7% of the patients had fewer than four visits and 40.0% had none. Among patients alive at one year, hazard ratios of death were 0.83 (0.78 to 0.88) for 4 to 7 visits, 0.84 (0.78 to 0.90) for 8 to 12 visits and 0.80 (0.73 to 0.87) for more than 12 visits, against fewer than four visits. With the tier of the same year, the hazard ratios were 0.31 for 4 to 7 visits, 0.25 for 8 to 12 visits and 0.16 for more than 12 visits. The cumulative incidence of a readmission with a cardiovascular diagnosis at five years was 55.8% after myocardial infarction, 54.5% after heart failure and 35.0% after stroke. The hazard ratio of readmission was 1.42 (1.32 to 1.53) for 4 to 7 visits. The simulation projected 37.5% of patients alive at ten years in the base case and 47.5% when 20 percentage points more patients reached eight or more visits a year.

Interpretation. JKN claims show low survival after a first acute cardiovascular admission and sparse follow-up, but claims cannot show whether visits protect patients or healthier patients attend more. The tier of visits counts contacts, not treatment. The tier of the same year builds part of the association into the design. The simulation carries the association forward as if the association were causal. Records of medicines dispensed, blood pressure, cholesterol and glucose results, cause of death and exact date of death would allow researchers to monitor continued treatment and test whether better follow-up changes survival.

Keywords: acute myocardial infarction; stroke; heart failure; secondary prevention; survival; readmission; national health insurance; claims data; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `cvd_cohort_analysis.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (14 scripts in R, with the style files of the render; 18 files in all). |
| `outputs/` | 1 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 25 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`data.table`, `dplyr`, `ggplot2`, `gt`, `gtsummary`, `haven`, `jsonlite`, `knitr`, `patchwork`, `scales`, `survival`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. The render reads intermediate files written by the analysis steps (`MAIN BPJS FKRTL DATASET 2015-2024.rds`, `MAIN BPJS FKTP DATASET 2015-2024.rds`, `MAIN BPJS MEMBER DATASET 2015-2024.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
5. Render the paper from the `paper/` folder: `cd paper && quarto render cvd_cohort_analysis.qmd`. The header comment of `cvd_cohort_analysis.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
6. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/14/ and update the suppression first.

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

<details><summary>Tables in outputs/ (1)</summary>

- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (25)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/annual_probabilities_by_tier.csv`
- `tables/cohort_flow.csv`
- `tables/cox_compare_fixed_vs_tv.csv`
- `tables/cox_death_fixed_tier.csv`
- `tables/cox_death_tier_each_year.csv`
- `tables/cox_readmission.csv`
- `tables/forest_tv.csv`
- `tables/km_by_type.csv`
- `tables/km_landmark_by_tier.csv`
- `tables/km_overall.csv`
- `tables/patients_by_year.csv`
- `tables/readmission_by_type.csv`
- `tables/readmission_estimates.csv`
- `tables/readmission_overall.csv`
- `tables/severity_validation.csv`
- `tables/simulation_parameters.csv`
- `tables/simulation_summary.csv`
- `tables/simulation_trace.csv`
- `tables/survival_estimates.csv`
- `tables/table_c1_characteristics.csv`
- `tables/tier_by_year.csv`
- `tables/tier_transitions.csv`
- `tables/visits_by_year_source.csv`
- `tables/zph_tests.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Survival After a First Acute Cardiovascular Admission, 2015-2024* (ARC Working Paper No. 14, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/14/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
