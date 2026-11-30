# Older People in Indonesia’s National Health Insurance, 2015-2024

ARC Working Paper No. 45, version 1 (29 November 2026). ARC Research Center, Aging Chronic Disease. ARC Working Papers, Volume 1, Issue 3 (Mothers, children and older people).

- Paper page: https://arcinstitute.or.id/working-papers/45/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-045-arc12-lansia-ltc-jkn/releases/tag/v1) (ARC-WP-045-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Populations are ageing worldwide, and Indonesia must plan health services for a growing number of older people (Beard et al., 2016). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the Indonesian population (Agustina et al., 2019; Mboi et al., 2018). Little is known from JKN claims about how many people aged 60 years or more the scheme serves, through which door older people enter, or which geriatric syndromes and chronic conditions the claims record. Little is known about how much hospital care concerns conditions that primary care can often prevent, care costs, or equality of service between provinces and membership segments. The analysis described older people’s claims from 2015 to 2024. The seven research questions covered the size, trend and profile of the served population, the pathway of care, hospital care, geriatric syndromes and outcomes, multimorbidity, cost and equality.

<details><summary>Abstract</summary>

Background. Populations are ageing worldwide, and Indonesia must plan health services for a growing number of older people (Beard et al., 2016). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), covers most of the Indonesian population (Agustina et al., 2019; Mboi et al., 2018). Little is known from JKN claims about how many people aged 60 years or more the scheme serves, through which door older people enter, or which geriatric syndromes and chronic conditions the claims record. Little is known about how much hospital care concerns conditions that primary care can often prevent, care costs, or equality of service between provinces and membership segments. The analysis described older people’s claims from 2015 to 2024. The seven research questions covered the size, trend and profile of the served population, the pathway of care, hospital care, geriatric syndromes and outcomes, multimorbidity, cost and equality.

Methods. The analysis used the regular sample of the BPJS Kesehatan Sample Data, covering about one per cent of members and weighted to produce national projections. The cohort comprised 590,123 patients aged 45 years or more with at least one primary care or hospital claim among 871,994 sampled members. Of the cohort, 246,075 patients were aged 60 years or more. The analysis described patients served each year, the entry point at first contact, use of primary and hospital care, hospital length of stay and severity, geriatric syndromes, and 14 chronic conditions recorded in claim diagnosis fields. The analysis also described admissions for ten conditions that primary care can often prevent, readmission, verified hospital spending, and the served rate by province and membership segment using the representation index, inverse care law ratio and Concentration Index. The descriptive analysis compares the exhibits with six hypotheses stated in the framework.

Findings. In the national projection, JKN served 13.3 million patients aged 60 years or more in 2024, 3.9 times the 3.4 million served in 2015. The number served fell by 8.4% in 2020 compared with 2019. Of the elderly patients, 79.2% entered through primary care. The share admitted directly rose from 10.0% among patients aged 60 to 69 years to 21.1% among patients aged 80 years or more. Among geriatric conditions, claims most often recorded cataract (14.5%), acute stroke (10.7%) and pneumonia (8.7%), while rarely recording dementia (0.91%) and frailty (0.56%). Of the inpatient episodes, 18.7% concerned one of ten conditions that primary care can often prevent. In the weighted distribution, 31.9% of patients had two or more recorded chronic conditions. Verified hospital spending rose from IDR 10.6 trillion in 2015 to IDR 36.7 trillion in 2024. The top 10% of patients accounted for 51.2% of spending, and mean cost per patient was 7.7 times as high for patients with four or more recorded conditions as for patients with none. Across provinces, the served rate ranged from 143 to 696 per 1,000 elderly members. Non-PBI patients used 1.98 times as many visits as PBI patients.

Interpretation. JKN claims show a growing number of elderly patients who enter through primary care, carry several cardiometabolic conditions and cost the scheme a rising amount, while the claims record geriatric syndromes and eastern provinces only thinly. The served number is a floor under the need for care because older people who never reach a facility or receive care at home are absent. Recorded levels of dementia and frailty are far below community estimates, so the claims reflect facility coding rather than the burden of the syndromes. The claims contain no functional score, so the claims cannot say how much long-term care older people need. The projections are scaled estimates from the sample. Monitoring the served rate by province and membership segment, the share of first contacts through direct admission among patients aged 70 years or more, the share of avoidable admissions and the recording of dementia and frailty would use data already held in the claims.

Keywords: older people; long-term care; geriatric syndromes; multimorbidity; national health insurance; claims data; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `Aging_LTC_JKN_Analysis.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (16 scripts in R, with the style files of the render; 20 files in all). |
| `outputs/` | 8 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 85 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`data.table`, `dplyr`, `forcats`, `ggplot2`, `gt`, `jsonlite`, `knitr`, `patchwork`, `ragg`, `rmapshaper`, `scales`, `sf`, `stringr`, `svglite`, `writexl`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. The render reads intermediate files written by the analysis steps (`A.rds`, `pt.rds`); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
5. Render the paper from the `paper/` folder: `cd paper && quarto render Aging_LTC_JKN_Analysis.qmd`. The header comment of `Aging_LTC_JKN_Analysis.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
6. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/45/ and update the suppression first.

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

<details><summary>Tables in outputs/ (8)</summary>

- `outputs/tables/E0_lansia_visiting_year.csv`
- `outputs/tables/G4_mm_dyads.csv`
- `outputs/tables/I2_equity_segment.csv`
- `outputs/tables/L0_1_cohort_flow.csv`
- `outputs/tables/framework_fig1.csv`
- `outputs/tables/A1_prev_year_total.csv`
- `outputs/tables/E0_lansia_visiting_year.csv`
- `outputs/tables/I2_equity_segment.csv`

</details>

<details><summary>Tables available on request under the data owner's terms (85)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `_numbers.csv`
- `tables/A1_prev_year_band.csv`
- `tables/A1_prev_year_total.csv`
- `tables/A2_pyramid.csv`
- `tables/A3_geo_island.csv`
- `tables/A3_geo_prov.csv`
- `tables/B1_fktp_dx_top.csv`
- `tables/B1_fktp_dx_top_table.csv`
- `tables/B2_coverage.csv`
- `tables/C1_util_year.csv`
- `tables/C2_los_band.csv`
- `tables/C3_severity.csv`
- `tables/C4_inp_dx_top.csv`
- `tables/C5_out_dx_top.csv`
- `tables/D1_referral_rate_year.csv`
- `tables/D2_referrer_type.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_entry_overall.csv`
- `tables/E1_entry_overall_table.csv`
- `tables/E1_member_faskes.csv`
- `tables/E2_entry_band.csv`
- `tables/E3_entry_segment.csv`
- `tables/E4_entry_year.csv`
- `tables/E5_entry_fkrtl_class.csv`
- `tables/E6_entry_dx_top.csv`
- `tables/F1_geriatric_prev.csv`
- `tables/F2_geriatric_by_band.csv`
- `tables/F3_acsc_breakdown.csv`
- `tables/F4_outcomes.csv`
- `tables/G1_mm_dist.csv`
- `tables/G2_mm_by_band.csv`
- `tables/G3_chronic_prev.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_percapita_band.csv`
- `tables/H3_cbg_top.csv`
- `tables/H4_pareto.csv`
- `tables/I1_served_rate_prov.csv`
- `tables/I3_repr_index.csv`
- `tables/J1_stable_subcohort.csv`
- `tables/J2_deserts.csv`
- `tables/J3_cost_by_mm.csv`
- `tables/J4_concentration_index.csv`
- `tables/J4b_icl_ratio.csv`
- `tables/J5_ses_gradient.csv`
- `tables/L0_2_strata_usia.csv`
- `tables/T1_karakteristik.csv`
- `tables/appendix_changes.csv`
- `tables/A1_prev_year_band.csv`
- `tables/A2_pyramid.csv`
- `tables/A3_geo_island.csv`
- `tables/A3_geo_prov.csv`
- `tables/B1_fktp_dx_top.csv`
- `tables/B2_coverage.csv`
- `tables/C1_util_year.csv`
- `tables/C2_los_band.csv`
- `tables/C3_severity.csv`
- `tables/C4_inp_dx_top.csv`
- `tables/C5_out_dx_top.csv`
- `tables/D1_referral_rate_year.csv`
- `tables/D2_referrer_type.csv`
- `tables/D3_referral_geo.csv`
- `tables/E1_entry_overall.csv`
- `tables/E1_member_faskes.csv`
- `tables/E2_entry_band.csv`
- `tables/E3_entry_segment.csv`
- `tables/E4_entry_year.csv`
- `tables/E5_entry_fkrtl_class.csv`
- `tables/E6_entry_dx_top.csv`
- `tables/F1_geriatric_prev.csv`
- `tables/F2_geriatric_by_band.csv`
- `tables/F3_acsc_breakdown.csv`
- `tables/F4_outcomes.csv`
- `tables/G1_mm_dist.csv`
- `tables/G2_mm_by_band.csv`
- `tables/G3_chronic_prev.csv`
- `tables/G4_mm_dyads.csv`
- `tables/H1_cost_year.csv`
- `tables/H2_cost_percapita_band.csv`
- `tables/H3_cbg_top.csv`
- `tables/H4_pareto.csv`
- `tables/I1_served_rate_prov.csv`
- `tables/I3_repr_index.csv`
- `tables/L0_1_cohort_flow.csv`
- `tables/L0_2_strata_usia.csv`
- `tables/T1_karakteristik.csv`

</details>

## How to cite

ARC Research Center, Aging Chronic Disease (2026). *Older People in Indonesia’s National Health Insurance, 2015-2024* (ARC Working Paper No. 45, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/45/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
