# Heart Attack in Indonesia’s National Health Insurance (JKN), 2017-2024

ARC Working Paper No. 15, version 1 (29 November 2026). ARC Research Center, Non-Communicable Diseases. ARC Working Papers, Volume 1, Issue 2 (Disease in JKN claims, 2015 to 2024).

- Paper page: https://arcinstitute.or.id/working-papers/15/
- Version 1 PDF: attached to the release [v1](https://github.com/arc-idn/wp-015-heart-attack/releases/tag/v1) (ARC-WP-015-v1.pdf)
- Licences: paper text and tables CC BY 4.0 (`LICENSE-text`), code MIT (`LICENSE`)

## The question

Acute myocardial infarction, commonly called a heart attack, is a time-critical emergency. Primary angioplasty lowers the risk of short-term death compared with thrombolytic therapy (Keeley et al., 2003). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), is the world’s largest single-payer scheme (Agustina et al., 2019). Little is known from JKN claims about how many people the scheme serves for heart attack, how patients reach and use hospital care, what happens after an admission, what the claims cost and whether care is equal. The analysis described heart attack in JKN claims from 2017 to 2024. Eight questions covered the number of patients served and how the number changed, patient profiles, routes into hospital, hospital care, the period after a first admission, spending, equality and comparison with the community.

<details><summary>Abstract</summary>

Background. Acute myocardial infarction, commonly called a heart attack, is a time-critical emergency. Primary angioplasty lowers the risk of short-term death compared with thrombolytic therapy (Keeley et al., 2003). The national health insurance scheme, Jaminan Kesehatan Nasional (JKN), is the world’s largest single-payer scheme (Agustina et al., 2019). Little is known from JKN claims about how many people the scheme serves for heart attack, how patients reach and use hospital care, what happens after an admission, what the claims cost and whether care is equal. The analysis described heart attack in JKN claims from 2017 to 2024. Eight questions covered the number of patients served and how the number changed, patient profiles, routes into hospital, hospital care, the period after a first admission, spending, equality and comparison with the community.

Methods. The analysis used the regular sample of BPJS Kesehatan Sample Data, a one per cent sample of households. The sample included 7,933 patients with 23,177 hospital claims coded I21 or I22 (ICD-10), weighted to the national projection. The analysis used raw claims and membership rows in the sample to calculate outcomes after a first admission, the route into care and admission rates, with 95% confidence intervals from the survey design. Spending was the verified amount of hospital claims. The 2018 national survey provided community prevalence. The descriptive analysis compares the exhibits with seven hypotheses.

Findings. The weighted number of patients served rose from 64,818 in 2017 to 170,168 in 2024, after a fall of 8.3% in 2020, and the served rate rose from 34.5 to 61.2 per 100,000 members. Men account for 65.5% of patients, and 84.5% of patients are aged 40 to 74. Of the first admissions, 55.2% had no recorded contact in the preceding month. Claims record revascularisation for 14.1% of inpatient episodes. Death in hospital ends 11.3% of the inpatient episodes, 77.4% (95% CI 74.6 to 80.0) of the adults with a first admission were alive one year after the discharge year, and 15.3% (95% CI 13.1 to 17.7) were readmitted within 30 days. The verified amount of hospital claims reached IDR 1.63 trillion in 2024, and the highest 5% of patients carry 34.9% of the amount. The served rate is 896 per 100,000 members in the non-worker segment and 153 in the regionally subsidised segment, and the survey prevalence of heart disease is 5.8 times the cumulative served rate per 1,000 members.

Interpretation. JKN serves a rapidly growing number of patients for heart attack, mostly men aged 40 to 74. Claims record revascularisation for a minority of admissions, with a smaller share in the oldest patients, in the subsidised segments and outside Java. People who die before reaching hospital leave no claim, so the number served is a lower bound on the burden. Death in hospital is a lower bound on death after a heart attack. Claims lack infarction type, time to treatment and procedure codes. Recorded survival is an upper bound because death records are incomplete in the early years. Four indicators would show whether care improves: the share of admissions with a recorded revascularisation by island group and segment, death in hospital within 30 days by age and severity, the share of discharged patients seen within 30 days, and the served rate by segment and island group.

Keywords: acute myocardial infarction; national health insurance; claims data; revascularisation; hospital mortality; health care costs; health inequality; Indonesia; JKN

</details>

## This repository is the paper

This working paper is published as an open repository. Its text, the code that produces every number in it, and the aggregate tables that passed a disclosure check are here, so anyone can read, rerun, question and improve the analysis. Contributions take the place of peer review: open an issue to report an error or ask a question, or open a pull request with a correction. An ARC editor reviews and merges, and a merged contribution makes its author a co-author of the next version. Each tagged release `vK` is version K of the paper on the ARC website. See `CONTRIBUTING.md`.

## What is in the repository

| Folder | Contents |
|---|---|
| `paper/` | The Quarto source of the paper: `AMI_JKN_Analysis.qmd` with its chapters in `paper/sections/`, `_quarto.yml` and the reference list. The links `paper/R` point to the code it runs. |
| `code/` | The analysis code (30 scripts in R, Python, with the style files of the render; 35 files in all). |
| `outputs/` | 1 aggregate tables behind the paper's exhibits that passed the disclosure check below. |
| `.env.example` | The names of the environment variables the code reads (paths and database settings). |

Paths to local folders and names of ARC machines in comments of the code and of the Quarto source were replaced by placeholders or environment variables; the analysis itself is unchanged.

**Not in the repository:** the restricted microdata and every file derived from individual records; 213 tables that did not pass the disclosure check (listed below); figure images, which the render draws again; workbooks that combine many tables; map boundary files; and internal working notes.

## Data access

**BPJS Kesehatan Sample Data (restricted).** The claims come from the BPJS Kesehatan Sample Data (Data Sampel BPJS Kesehatan), a sample of members of Indonesia's national health insurance scheme (JKN) with their primary care (FKTP) and hospital (FKRTL) claims, released by BPJS Kesehatan to registered researchers. Researchers apply to BPJS Kesehatan through its JKN data portal (linked from https://www.bpjs-kesehatan.go.id) or by a written request with a research proposal to the agency's public information office (PPID). The data are released under BPJS Kesehatan's terms of use, so ARC cannot share the files, and no row of them is in this repository.

## How to reproduce the paper

1. Obtain the data through the route above. Keep the files outside this repository, or under `data/`, which git ignores.
2. Install Quarto (1.4 or later); R (4.3 or later) with the packages the code loads (`DBI`, `RPostgres`, `data.table`, `dplyr`, `duckdb`, `forcats`, `ggalluvial`, `ggplot2`, `ggrepel`, `gt`, `haven`, `jsonlite`, `knitr`, `patchwork`, `ragg`, `rmapshaper`, `scales`, `sf`, `stringr`, `survey`, `survival`, `svglite`, `tidyr`, `writexl`); Python 3 with the modules the scripts import (`arc_deck`, `duckdb`, `matplotlib`, `numpy`, `pandas`, `the`).
3. Copy `.env.example` to `.Renviron` in the repository folder (or export the variables) and fill in the values; `ARC_DATAVERSE` points to the folder that holds the data files.
4. If you work from a PostgreSQL copy of the sample, run the extraction scripts first; they read the connection settings from the `BPJS_DB_*` variables: `code/R/00_extract.R`, `code/R/00b_extract_outcomes.R`.
5. The render reads intermediate files written by the analysis steps (`cohort_fktp_contacts_raw.rds`, `fkrtl_ami_candidates.rds`, `fkrtl_cohort_claims_raw.rds`, `fkrtl_cohort_dx.rds`, `member_raw.rds`, `member_status_raw.rds` and others); these hold results computed from individual records and are not in the repository, so they are rebuilt from the data by the code.
6. Render the paper from the `paper/` folder: `cd paper && quarto render AMI_JKN_Analysis.qmd`. The header comment of `AMI_JKN_Analysis.qmd` describes the order of the steps. The render writes the tables behind the exhibits to `paper/outputs/`, which git ignores.
7. Compare the result with the version 1 PDF and with the tables in `outputs/`. If a number differs, open an issue.

On Windows, git may check out the folder links in `paper/` (`paper/R`) as small text files; copy the folders of the same name from `code/` into `paper/` instead.

**Round 3 suppression.** The published edition carries further suppression from the third independent disclosure review (29 November 2026) that the paper source does not make by itself: cells withheld so that a small cell cannot be recovered by subtraction, groups merged, sentences reworded, and figure bars and labels removed. After every render, `paper/disclosure/round3/apply_round3.py` applies these edits to the rendered page, before the disclosure gate (`paper/_quarto.yml`). A rerun reproduces the published exhibits only through these steps. The step fails closed: if the rerun's page no longer matches the page the suppression was written for, the render stops and the page is renamed `<name>.NOT-FOR-PUBLICATION.html`. Nothing from a rerun is republished without that review: compare the page with the published version at https://arcinstitute.or.id/working-papers/15/ and update the suppression first.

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

<details><summary>Tables available on request under the data owner's terms (213)</summary>

These tables were withheld because the check could not verify them; they are available on request under the data owner's terms (partnership@arcinstitute.or.id).

- `cv-outcomes/outputs/cv_equity_gap.csv`
- `cv-outcomes/outputs/cv_incidence.csv`
- `cv-outcomes/outputs/cv_outcomes_strata.csv`
- `cv-outcomes/outputs/cv_provenance.csv`
- `_numbers.csv`
- `followup/fu_cohort.csv`
- `followup/fu_curve.csv`
- `followup/fu_strata.csv`
- `followup/ra_lapse.csv`
- `followup/ra_strata.csv`
- `pathway/path_dist.csv`
- `pathway/path_flow3.csv`
- `pathway/path_outcome.csv`
- `pathway/path_regular.csv`
- `pathway/path_steps.csv`
- `pathway/path_summary.csv`
- `pathway/sankey_links.csv`
- `pathway/sankey_nodes.csv`
- `tables/A1_year_total.csv`
- `tables/A1_year_type.csv`
- `tables/A2_case_rule.csv`
- `tables/A2_prev_rate.csv`
- `tables/A2_prev_rate_tab.csv`
- `tables/A3_incidence.csv`
- `tables/A4_year_age.csv`
- `tables/A4_year_age_wide.csv`
- `tables/A5_age_sex.csv`
- `tables/A5_pyramid.csv`
- `tables/A6_sex.csv`
- `tables/A7_geo_island.csv`
- `tables/A7_geo_prov.csv`
- `tables/B1_fktp_year.csv`
- `tables/B1_fktp_year_tab.csv`
- `tables/B2_coverage.csv`
- `tables/C1_care_level.csv`
- `tables/C2_care_year.csv`
- `tables/C3_sev_age.csv`
- `tables/C3_sev_fkl23.csv`
- `tables/C4_los_band.csv`
- `tables/C4_los_type.csv`
- `tables/C4_los_year.csv`
- `tables/C5_kelas_rs.csv`
- `tables/C5_ownership.csv`
- `tables/C6_dx_top.csv`
- `tables/D1_referrer_type.csv`
- `tables/D2_referral_geo.csv`
- `tables/D2_referral_geo_tab.csv`
- `tables/D3_referral_rate.csv`
- `tables/D4_ref_gate_setting.csv`
- `tables/E1_mf_geo.csv`
- `tables/E1_mf_geo_tab.csv`
- `tables/F0_cohort.csv`
- `tables/F0_ihd_context.csv`
- `tables/F0_ihd_context_tab.csv`
- `tables/F1_cfr_age.csv`
- `tables/F1_cfr_age_tab.csv`
- `tables/F1_cfr_sex.csv`
- `tables/F1_cfr_type.csv`
- `tables/F2_cfr_sev.csv`
- `tables/F3_mort30_age.csv`
- `tables/F3_mort30_age_tab.csv`
- `tables/F3_mort30_sex.csv`
- `tables/F4_cfr_year.csv`
- `tables/F5_mort_overall.csv`
- `tables/F5_readmit.csv`
- `tables/F5_readmit_tab.csv`
- `tables/F6_table1.csv`
- `tables/G1_comorbid.csv`
- `tables/G2_comorbid_count.csv`
- `tables/H1_cost_year.csv`
- `tables/H1_cost_year_tab.csv`
- `tables/H2_cost_age.csv`
- `tables/H2_cost_age_tab.csv`
- `tables/H3_cost_island.csv`
- `tables/H3_cost_revasc.csv`
- `tables/H3_cost_setting.csv`
- `tables/H4_cbg_top.csv`
- `tables/H5_cost_modality.csv`
- `tables/H5_cost_modality_tab.csv`
- `tables/H5_pareto.csv`
- `tables/H5_vhc.csv`
- `tables/H5_vhc_tab.csv`
- `tables/I10_age_std_seg.csv`
- `tables/I10_age_std_seg_tab.csv`
- `tables/I1_equity_seg.csv`
- `tables/I1_equity_seg_tab.csv`
- `tables/I2_served_island.csv`
- `tables/I3_served_prov.csv`
- `tables/I4_kelas_pt.csv`
- `tables/I4_served_age.csv`
- `tables/I5_repr_sex.csv`
- `tables/I8_served_rate_seg.csv`
- `tables/I9_conc_index.csv`
- `tables/I9_ses_gradient.csv`
- `tables/I9_ses_gradient_tab.csv`
- `tables/K0_cohort.csv`
- `tables/K10_back.csv`
- `tables/K11_back_tab.csv`
- `tables/K12_every_admission.csv`
- `tables/K12_trend_long.csv`
- `tables/K13_trend_tab.csv`
- `tables/K14_trend_test.csv`
- `tables/K1_km.csv`
- `tables/K1b_km_year.csv`
- `tables/K2_km_tab.csv`
- `tables/K2b_km_year_tab.csv`
- `tables/K3_km_conditions.csv`
- `tables/K4_death_record.csv`
- `tables/K4b_readmit_groups.csv`
- `tables/K4b_readmit_tab.csv`
- `tables/K4b_readmit_year.csv`
- `tables/K5_mort30_conditions.csv`
- `tables/K5a_followup_groups.csv`
- `tables/K6_mort30_year.csv`
- `tables/K6a_followup_tab.csv`
- `tables/K6b_admissions_year.csv`
- `tables/K6c_admissions_age.csv`
- `tables/K7_reconciliation.csv`
- `tables/K7b_admissions_year_tab.csv`
- `tables/K7c_admissions_age_tab.csv`
- `tables/K8_reproduction_check.csv`
- `tables/K8b_admissions_trend.csv`
- `tables/K9_readmission_conditions.csv`
- `tables/L1_markov.csv`
- `tables/L1_markov_panel.csv`
- `tables/L1_referral_steps.csv`
- `tables/L1b_markov_matrix.csv`
- `tables/L2_route.csv`
- `tables/L2b_pathways.csv`
- `tables/L2c_pathway_flow.csv`
- `tables/L2d_pathway_island.csv`
- `tables/L2d_pathway_segment.csv`
- `tables/L3_route_island.csv`
- `tables/L3b_pathway_table.csv`
- `tables/L3c_pathway_year.csv`
- `tables/L3d_pathway_regularity.csv`
- `tables/L4_route_outcome.csv`
- `tables/L5_route_year.csv`
- `tables/L6_first_record_family.csv`
- `tables/L7_flow_coronary.csv`
- `tables/M1_equity_matrix.csv`
- `tables/M2_segment_rates.csv`
- `tables/M3_age_island_rates.csv`
- `tables/M4_service_segment_island.csv`
- `tables/M5_mort30_segment.csv`
- `tables/M6_mort30_age_island.csv`
- `tables/M7_surv1_segment_island.csv`
- `tables/M8_death_record_group.csv`
- `tables/N1_segment_rates_year.csv`
- `tables/N2_segment_gap.csv`
- `tables/N3_mort30_segment_year.csv`
- `tables/N4_mort30_segment_period.csv`
- `tables/O_adm_age.csv`
- `tables/O_adm_repeat_share.csv`
- `tables/O_adm_trend.csv`
- `tables/O_adm_year.csv`
- `tables/O_back.csv`
- `tables/O_cohort.csv`
- `tables/O_death_record.csv`
- `tables/O_death_record_group.csv`
- `tables/O_gap.csv`
- `tables/O_incidence.csv`
- `tables/O_incidence_agestd.csv`
- `tables/O_incidence_pooled.csv`
- `tables/O_index.csv`
- `tables/O_km.csv`
- `tables/O_km_year.csv`
- `tables/O_markov.csv`
- `tables/O_markov_panel.csv`
- `tables/O_mort30_agestd.csv`
- `tables/O_ratio_check.csv`
- `tables/O_route.csv`
- `tables/O_route_island.csv`
- `tables/O_route_key.csv`
- `tables/O_route_outcome.csv`
- `tables/O_route_segment.csv`
- `tables/O_route_year.csv`
- `tables/O_segment_periods.csv`
- `tables/O_service.csv`
- `tables/O_strata.csv`
- `tables/O_trend.csv`
- `tables/O_trend_test.csv`
- `tables/P10_typology.csv`
- `tables/P11_survival_3y_by_period.csv`
- `tables/P12_year_ci.csv`
- `tables/P13_pyramid_ci.csv`
- `tables/P14_visits_dist.csv`
- `tables/P1_outpatient_profile.csv`
- `tables/P2_outpatient_visits.csv`
- `tables/P2b_outpatient_gaps.csv`
- `tables/P3_setting_by_year.csv`
- `tables/P4_curve.csv`
- `tables/P4_time_to_first_admission.csv`
- `tables/P5_outpatient_spend.csv`
- `tables/P6_outpatient_only_share.csv`
- `tables/P7_death_recorded_by_group.csv`
- `tables/P8_served_rates.csv`
- `tables/P9_flow_counts.csv`
- `tables/S1_sens_pathway.csv`
- `tables/S1_sens_pathway_tab.csv`
- `tables/S2_cfr_pathway.csv`
- `tables/S2_cfr_pathway_tab.csv`
- `tables/T1_gap_natl.csv`
- `tables/T2_gap_prov.csv`
- `tables/T2_gap_prov_tab.csv`
- `tables/X1_revasc_year.csv`
- `tables/X1_revasc_year_tab.csv`
- `tables/X2_revasc_age.csv`
- `tables/X3_revasc_island.csv`
- `tables/X3_revasc_seg.csv`
- `tables/X4_cfr_revasc.csv`
- `tables/X5_iccu.csv`
- `tables/X5_type_split.csv`

</details>

## How to cite

ARC Research Center, Non-Communicable Diseases (2026). *Heart Attack in Indonesia’s National Health Insurance (JKN), 2017-2024* (ARC Working Paper No. 15, version 1). ARC Institute. https://arcinstitute.or.id/working-papers/15/

`CITATION.cff` holds the same reference in a form GitHub and reference managers read.

## Licences

The code in `code/` is released under the MIT licence (`LICENSE`). The paper text in `paper/` and the tables in `outputs/` are released under the Creative Commons Attribution 4.0 International licence (`LICENSE-text`). The data themselves belong to their owners and are not covered by either licence.
