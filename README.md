# Oral and Dental Health in National Health Insurance, 2015-2024

ARC Working Paper No. 19, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/19/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-019-dental/releases/tag/v1) (ARC-WP-019-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Oral conditions rank among the world’s most common health problems, and untreated caries in permanent teeth is the most common oral condition (GBD 2017 Oral Disorders Collaborators et al., 2020). Little is known from JKN claims about how many patients with oral and dental disease the scheme serves, where care is provided or how late patients come to care. Little is also known from JKN claims about hospital costs and whether access is equal across provinces and membership segments. The study described patients with oral and dental disease served by JKN from 2015 to 2024.

<details><summary>Abstract</summary>

Background. Oral conditions rank among the world’s most common health problems, and untreated caries in permanent teeth is the most common oral condition (GBD 2017 Oral Disorders Collaborators et al., 2020). Little is known from JKN claims about how many patients with oral and dental disease the scheme serves, where care is provided or how late patients come to care. Little is also known from JKN claims about hospital costs and whether access is equal across provinces and membership segments. The study described patients with oral and dental disease served by JKN from 2015 to 2024.

Methods. The analysis used the regular sample of BPJS Kesehatan Sample Data, a one per cent sample of households. The sample included 384,256 patients with a claim coded K00 to K14 in primary care or hospital. The sample was weighted to 32.8 million patients in the national projection of JKN members. The analysis counted patients served each year and calculated the annual rate per 1,000 members. The analysis described the setting, conditions, visit counts, referral and facility district and measured the verified amount of hospital claims. Rates were compared by province, area and membership segment. Patients served were also compared with oral problems reported in the 2018 community survey.

Findings. The weighted number of patients served rose from 2.44 million in 2015 to 8.39 million in 2024. Primary care alone served 81.5% of the patients, and 46.5% made only one visit. The ratio of patients with pulp and periapical disease to patients with caries rose from 1.56 in 2015 to 3.01 in 2024. Outpatient visits accounted for 96.6% of hospital visits, and 69.2% of hospital episodes occurred in patients’ districts of residence. The verified amount of hospital claims was IDR 2.41 trillion in 2024. The costliest 10% of hospital patients carried 69.8% of the amount. The cumulative rate per 1,000 members was 189.5 in the salaried segment versus 70.6 in the segment subsidised by regional budgets, and 155.1 in cities versus 95.0 in districts. Patients served in 2024 corresponded to 2.8% of the population by the paper’s proxy, against 10.2% of the population that received care from a dental health professional in 2018.

Interpretation. JKN serves a growing number of patients with oral and dental disease, almost all in primary care. Claims show care that arrives late and lower use in subsidised segments, districts and the eastern provinces, but cannot show how much population need the care meets. The number served is a lower bound of oral disease in the community. The ratio of pulp disease to caries is a proxy for late care. The annual rate uses the same base of members across years. Procedure codes, members in each year and care outside JKN would show whether care follows need.

Keywords: oral health; dental caries; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_dental_EN.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (17 scripts in R, with the style files of the render; 22 files in all). |
| `outputs/` | 3 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 103 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `bit64`, `dplyr`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `scales`, `tibble`, `tidyr`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/sql_engine/engine_dental.R`, `code/R/sql_engine/extract_geo_resfac_island.R`.
5. The render reads intermediate files written by the analysis steps (`dental_claim_rows.rds`, `dental_jkn_aggregates.rds`, `dental_jkn_geo_resfac_island.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_dental_EN.qmd`. The header comment of `report_dental_EN.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

## Pitfalls of the claims data, and checks before trusting a rerun

A rerun that misses one of these points gives plausible but different numbers, without an error:

1. The case definition reads the admission diagnosis (FKL15A), the primary diagnosis (FKL16), the other diagnosis
   fields (FKL17A, FKL18 and the secondary diagnoses, SDX) and, in primary care, FKP15. FKL15A is empty in 2015 and
   2016, when the diagnosis is held in FKL16, so a definition on FKL15A alone loses two years. FKL17A alone is almost
   always a follow-up code and does not define a case.
2. The INA-CBG case-mix code (FKL19A) is numeric before 2017 and a description from 2017. A procedure identified by
   its description (surgery, endoscopy, dialysis, transfusion) can be counted from 2017 only.
3. Counts read from the database as 64-bit integers (`bit64::integer64`) print as nonsense values unless `bit64` is
   loaded and the columns are converted before arithmetic.
4. The member key PSTV01 is text in the hospital claims and a number in the primary-care claims and the member file.
   Convert both sides to the same type in every join, or the join returns no rows.
5. The concentration index is computed on the original segment labels (PBI APBN, PBI APBD, PBPU (Mandiri), PPU,
   Bukan Pekerja); computing the index on translated labels drops segments and changes the value.
6. In `dplyr::summarise()`, a column that is reassigned is not the original column for the rest of the same call;
   compute a ratio before reassigning a count, or give the count a new name.
7. The sample has no hospital identifier (FKL03 is a date), and the referral link FKP02 is mostly empty.

Field codes used throughout: FKL10 1 outpatient, 2 inpatient; FKL14 = 3 death in hospital; FKL23 severity 2 mild,
3 moderate, 4 severe; FKL48 verified amount; PSTV15 weight; PSTV18 year of death.

Checks before trusting a rerun: the burden series covers 2015 to 2024; no case-fatality or rate table is all zero; the
concentration index does not change between language editions; weighted counts exceed sample counts and totals agree
across tables.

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

<details><summary>Tables in outputs/ (3)</summary>

- `outputs/tables/B5_visits_by_diagnosis.csv`
- `outputs/tables/C1_cond_mix.csv`
- `outputs/tables/framework_fig1.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (103)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_prev_year.csv`
- `tables/A1_prev_year_tab.csv`
- `tables/A2_util_year.csv`
- `tables/A2_util_year_tab.csv`
- `tables/A3_pyramid.csv`
- `tables/A3_pyramid_tab.csv`
- `tables/A4_geo_island.csv`
- `tables/A5_geo_prov.csv`
- `tables/A6_child_year.csv`
- `tables/A7_top_kab.csv`
- `tables/A8_util_ageband.csv`
- `tables/B1_fktp_dx.csv`
- `tables/B1_fktp_dx_tab.csv`
- `tables/B2_coverage.csv`
- `tables/B2_coverage_tab.csv`
- `tables/B3_fktp_dx_island.csv`
- `tables/B3_fktp_dx_island_tab.csv`
- `tables/B3_gatekeeping.csv`
- `tables/B4_visits_per_pt.csv`
- `tables/B4_visits_per_pt_tab.csv`
- `tables/B5_gatekeeping.csv`
- `tables/B5_visits_by_diagnosis_fig.csv`
- `tables/B6_diagnoses_by_visits.csv`
- `tables/C1_cond_mix_tab.csv`
- `tables/C2_latecare_tab.csv`
- `tables/C2_latecare_year.csv`
- `tables/C3_cond_year.csv`
- `tables/C3_cond_year_tab.csv`
- `tables/C4_cond_age.csv`
- `tables/C4_cond_age_tab.csv`
- `tables/C5_cond_sex.csv`
- `tables/C5_cond_sex_tab.csv`
- `tables/D1_ref_gate.csv`
- `tables/D1_ref_gate_tab.csv`
- `tables/D1_setting.csv`
- `tables/D1_setting_tab.csv`
- `tables/D2_fkrtl_dx.csv`
- `tables/D2_fkrtl_dx_tab.csv`
- `tables/D2_ref_type.csv`
- `tables/D2_ref_type_tab.csv`
- `tables/D3_extraction_proxy.csv`
- `tables/D3_extraction_proxy_tab.csv`
- `tables/D3_ref_geo.csv`
- `tables/D3_ref_geo_tab.csv`
- `tables/D4_extraction_year.csv`
- `tables/D4_extraction_year_tab.csv`
- `tables/D5_referral_gate.csv`
- `tables/D6_referrer_type.csv`
- `tables/D7_referral_geo.csv`
- `tables/E1_geo_resfac.csv`
- `tables/E1_geo_resfac_tab.csv`
- `tables/E1_resfac.csv`
- `tables/E2_geo_outdist.csv`
- `tables/E2_geo_outdist_tab.csv`
- `tables/E2_resfac_island.csv`
- `tables/E3_deserts.csv`
- `tables/E3_deserts_tab.csv`
- `tables/F6_table1.csv`
- `tables/F_cascade_ski.csv`
- `tables/F_cascade_ski_tab.csv`
- `tables/H1_cost_year.csv`
- `tables/H1_cost_year_tab.csv`
- `tables/H2_cost_setting.csv`
- `tables/H2_cost_setting_tab.csv`
- `tables/H3_cost_age.csv`
- `tables/H3_cost_age_tab.csv`
- `tables/H4_cbg.csv`
- `tables/H4_cost_pareto.csv`
- `tables/H4_cost_pareto_tab.csv`
- `tables/H5_pareto.csv`
- `tables/I0_annual_rate.csv`
- `tables/I0_annual_rate_tab.csv`
- `tables/I1_repr_index.csv`
- `tables/I1_repr_index_tab.csv`
- `tables/I1_served_prov.csv`
- `tables/I1_served_prov_tab.csv`
- `tables/I2_segment.csv`
- `tables/I2_segment_tab.csv`
- `tables/I3_urban.csv`
- `tables/I3_urban_tab.csv`
- `tables/I4_prev_year_island.csv`
- `tables/I4_prev_year_island_tab.csv`
- `tables/I5_prev_year_seg.csv`
- `tables/I5_prev_year_seg_tab.csv`
- `tables/I5_ses_gradient.csv`
- `tables/I5_ses_gradient_tab.csv`
- `tables/I6_conc_index.csv`
- `tables/I6_conc_index_tab.csv`
- `tables/I6_repr_index.csv`
- `tables/I6_repr_index_tab.csv`
- `tables/I7_age_std_seg.csv`
- `tables/I7_age_std_seg_tab.csv`
- `tables/I7_conc_index.csv`
- `tables/I8_ses_referral.csv`
- `tables/I9_agestd.csv`
- `tables/J1_bench_gap.csv`
- `tables/L0_fkrtl_split.csv`
- `tables/L0_fkrtl_split_tab.csv`
- `tables/L0_flow.csv`
- `tables/L0_sdx_primary_mix.csv`
- `tables/L0_sdx_primary_mix_tab.csv`
- `tables/L0_strata.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Oral and Dental Health in National Health Insurance, 2015-2024* (ARC Working Paper No. 19, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/19/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
