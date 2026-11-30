# Skin and Subcutaneous Disease in JKN, 2015-2024

ARC Working Paper No. 40, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/40/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-040-skin-disease-jkn/releases/tag/v1) (ARC-WP-040-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Skin conditions ranked fourth among causes of nonfatal disease burden worldwide in 2010 (Hay et al., 2014). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital services, but excludes services with an aesthetic purpose (Agustina et al., 2019; Republik Indonesia, 2018). Little is known from JKN claims about how many patients with skin and subcutaneous disease the scheme serves, the patients’ characteristics, where patients receive care, how often skin infections lead to admission, what care costs and whether access is equal. The analysis described patients with skin and subcutaneous disease and leprosy served by JKN from 2015 to 2024. The analysis addressed eight research questions on patient numbers and profiles, diagnostic groups, care, referral, severity, cost and equity.

<details><summary>Abstract</summary>

Background. Skin conditions ranked fourth among causes of nonfatal disease burden worldwide in 2010 (Hay et al., 2014). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), pays for primary care and hospital services, but excludes services with an aesthetic purpose (Agustina et al., 2019; Republik Indonesia, 2018). Little is known from JKN claims about how many patients with skin and subcutaneous disease the scheme serves, the patients’ characteristics, where patients receive care, how often skin infections lead to admission, what care costs and whether access is equal. The analysis described patients with skin and subcutaneous disease and leprosy served by JKN from 2015 to 2024. The analysis addressed eight research questions on patient numbers and profiles, diagnostic groups, care, referral, severity, cost and equity.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, weighted to national projections. The sample included 395,751 patients with a claim coded L00 to L08, L20 to L30, L40, L50, L60 to L99 or A30 (78,543 with a hospital claim, 361,376 with a primary-care claim and 44,168 with both). The analysis described patients served per 100,000 members. The analysis compared diagnostic groups, age, sex, membership segment and island with all members. The analysis also described primary and hospital care, referral, admissions for skin infections that primary care could manage, the case fatality of cellulitis, and other diseases. The cost analysis described the amount verified by BPJS Kesehatan and the concentration of spending. The analysis assessed equity across membership segments with a representation index, inverse care law ratios and a concentration index. The descriptive analysis read the exhibits against seven hypotheses stated in the framework.

Findings. In 2024, JKN served 7,002,554 weighted patients, or 2,520 per 100,000 members, compared with 2,224,942 patients and 1,419 in 2015, with a fall in 2020 and 2021. By diagnostic group, dermatitis and eczema accounted for 68.4% of the patients and skin infections for 19.4%. Among the weighted patients, 81.2% were seen only in primary care. Admissions for skin infections that primary care could manage accounted for 33.0% of admissions with a skin code, and the case fatality of admissions with cellulitis was 4.1%, with 7.0% at 75 years or older. The verified amount of hospital claims was IDR 2,842.8 billion in 2024 and IDR 13.3 trillion over the ten years, an upper bound. The costliest 10% of the patients accounted for 56.0% of the amount. The cumulative served rate in the segments that were not subsidised was 1.88 times the rate in the subsidised segments.

Interpretation. JKN claims record a large and growing number of patients with dermatitis, eczema and skin infections. Most patients are seen in primary care, while hospital care for a smaller group accounts for most of the verified amount. Patients are concentrated in the segments that are not subsidised. The number of patients is a lower bound for skin disease in the population because many skin conditions are treated at home or never treated. The claims record neither lesion extent nor drugs. Recording lesion extent and severity on every claim and monitoring the share of preventable skin-infection admissions and the case fatality of cellulitis by age group would allow tracking of skin disease care.

Keywords: skin disease; dermatitis; eczema; psoriasis; skin infection; cellulitis; leprosy; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `report_skin_disease.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (18 scripts in R, with the style files of the render; 22 files in all). |
| `outputs/` | 3 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 44 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `data.table`, `dplyr`, `ggplot2`, `ggrepel`, `gt`, `jsonlite`, `knitr`, `lubridate`, `ragg`, `readxl`, `rmapshaper`, `sf`, `stringr`, `svglite`, `tibble`, `tidyr`, `tidyselect`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`.
5. The render reads intermediate files written by the analysis steps (`fkrtl_skin_claims.rds`, `fktp_skin_claims.rds`, `member_latest.rds`, `member_skin.rds`, `ref_counts.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render report_skin_disease.qmd`. The header comment of `report_skin_disease.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/40/ and update the suppression first.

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

- `outputs/tables/A4_age_dist.csv`
- `outputs/tables/A5_geo_island.csv`
- `outputs/tables/A6_period_patients.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (44)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_served_prev_per100k.csv`
- `tables/A2_stable_cohort.csv`
- `tables/A3_diagnostic_subgroups.csv`
- `tables/A4_age_sex.csv`
- `tables/A5_geo_prov.csv`
- `tables/A6_period_care.csv`
- `tables/A6_period_groups.csv`
- `tables/B1_coverage.csv`
- `tables/B2_fktp_dx.csv`
- `tables/C1_setting.csv`
- `tables/C2_los_class.csv`
- `tables/C2_los_group.csv`
- `tables/C3_ownership.csv`
- `tables/C4_emergency.csv`
- `tables/D1_referral_rate.csv`
- `tables/D2_referrer.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_member_facility.csv`
- `tables/E2_out_of_district.csv`
- `tables/F0_cohort_flow.csv`
- `tables/F0_leprosy.csv`
- `tables/F1_acsc_summary.csv`
- `tables/F1_acsc_year.csv`
- `tables/F2_years_active.csv`
- `tables/F3_psoriasis_summary.csv`
- `tables/F3_psoriasis_tier.csv`
- `tables/F4_cellulitis_cfr_age.csv`
- `tables/F4_cellulitis_year.csv`
- `tables/F5_dm_skininf_link.csv`
- `tables/F6_mortality.csv`
- `tables/G1_comorbidity.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_group.csv`
- `tables/H2_cost_setting.csv`
- `tables/H3_pareto.csv`
- `tables/H4_cbg_top.csv`
- `tables/I1_representation_index.csv`
- `tables/I2_served_rate_prov.csv`
- `tables/I3_ses_gradient_psor.csv`
- `tables/I3_ses_gradient_skin.csv`
- `tables/I5_formal_equity.csv`
- `tables/Table1_characteristics.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Skin and Subcutaneous Disease in JKN, 2015-2024* (ARC Working Paper No. 40, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/40/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
