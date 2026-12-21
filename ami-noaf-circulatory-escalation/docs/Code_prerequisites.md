# Authorized data prerequisites and execution order

## Required source and derived objects

Source releases: MIMIC-IV v3.0 and eICU-CRD v2.0. The SQL refers to source schemas mimiciv_hosp, mimiciv_icu, and mimiciv_derived in MIMIC-IV, and public in eICU. The required historical WORK objects referenced in the revision SQL are listed below. Check their presence and column types with Q0 before execution. These are database prerequisites, not distributed files. Q0 row counts were estimates; the cohort counts below were confirmed by the revision audit.

| MIMIC-IV: work_noaf_ami | eICU-CRD: work_noaf_ami_eicu |
| --- | --- |
| ami_icu_base | ami_icu_base_strict |
| ami_icu_no_prior_af | ami_icu_no_preexisting_af |
| export_mimic_core_model | export_eicu_core_model |
| features_labs_pre24 | features_labs_pre24_dx |
| features_vitals_pre6 | features_vitals_pre6_dx |
| model_cohort_v1 | model_cohort_dx_v2 |
| model_dataset_for_r_v1 | model_dataset_dx_v2 |
| noaf_candidates | noaf_candidates_dx |
| noaf_candidates_fast | af_dx_events |
| noaf_outcome_v3 | noaf_outcome_dx_v2 |
| rhythm_itemids | af_rhythm_events |
| | vaso_dose_window_dx |
| | vaso_window_dx |

The study analyzes ICU stays. The retained historical AMI and prior/early AF/AFL definitions determine the candidate population. Q1–Q4 document and audit cohort membership, eligibility, timing rules, index and source-defined vasoactive exposure; follow the revised manuscript Methods for interpretation.

| Audited stage | MIMIC-IV | eICU-CRD |
| --- | ---: | ---: |
| AMI ICU base | 7,635 | 9,282 |
| After prior/baseline AF/AFL exclusion | 6,871 | 8,319 |
| Index candidates | 893 | 246 |
| Originally eligible/observable | 739 | 215 |
| After chronology audit | 738 | 212 |
| Corrected composite events | 243 | 39 |

All candidate indices were at least 6 hours after ICU admission and before ICU discharge. The MIMIC-IV index was charted AF/AFL at item 220048; the eICU index matched the earliest AF/AFL offset in the retained diagnosis-event table. Eligibility was based on at least 24 hours remaining in ICU or recorded death within 24 hours. The endpoint was a composite of vasoactive/inotropic initiation, a same-agent maximum-rate increase of at least 20%, addition of a distinct agent, or recorded death within 24 hours. eICU death used the expired hospital-discharge proxy. Chronology correction excluded one MIMIC-IV row with death preceding the index and three eICU rows with hospital discharge preceding ICU discharge. The alternative definitions and clinical characterization are sensitivity or exploratory analyses, not replacements for the primary endpoint.

## SQL block execution

Execute Q0A and Q0B separately in each database, then the matching named Q1, Q2 and Q3 blocks to audit the historical cohorts and source data. Execute the blocks below to generate local R inputs. These files contain patient-level derived records; maintain them under the applicable data use agreements.

| Database | SQL block | Local filename or action |
| --- | --- | --- |
| MIMIC-IV | Q4_MIMIC_EXPORT | MIMIC_NOAF_Q4.csv |
| eICU-CRD | Q4_EICU_EXPORT | eICU_NOAF_Q4.csv |
| MIMIC-IV | Q4_MIMIC_LAB | MIMIC_NOAF_Q4_LAB.csv (timestamp-availability sensitivity) |
| MIMIC-IV | Q5_MIMIC_SOURCES | Metadata grid; no export necessary |
| MIMIC-IV | Q5_MIMIC_CLINICAL | MIMIC_NOAF_Q5.csv |
| MIMIC-IV | Q5_MIMIC_ICD | MIMIC_NOAF_Q5_ICD.csv (optional date-only coded revascularization description) |
| eICU-CRD | Q5_EICU_SOURCES | Metadata grid; no export necessary |
| eICU-CRD | Q5_EICU_CLINICAL | eICU_NOAF_Q5.csv |

Export UTF-8 CSV with headers via the authorized database client. The R master can run basic Q4 analysis with the two Q4 cohort exports; include Q4_MIMIC_LAB for laboratory timing sensitivity and both Q5 clinical exports for the complete revision analysis. Include the optional ICD extract to reproduce that supplementary description. Q4 and Q5 files, original core/extended exports, individual predictions and local R workspaces must remain private.

## Predictor specification

All predictor measurement windows precede the index. The fixed fit uses training-cohort imputation medians and continuous-variable standardization parameters, log1p transformation of WBC and platelet count, and the sex indicator coded 0/1. The fixed prediction script contains exact range checks and rounded numerical parameters.

| Variable | Unit / definition |
| --- | --- |
| age | Years |
| male | 1 male, 0 female |
| hr_mean_pre6 | Mean heart rate, previous 6 h (beats/min) |
| map_min_pre6 | Minimum mean arterial pressure, previous 6 h (mm Hg) |
| bicarbonate_min_pre24 | Minimum bicarbonate, previous 24 h (mmol/L) |
| wbc_max_pre24 | Maximum white blood cell count, previous 24 h (10^9/L) |
| platelet_min_pre24 | Minimum platelet count, previous 24 h (10^9/L) |
| vaso_agent_count_pre6 | Number of distinct vasoactive/inotropic agents, previous 6 h |

The R master is the reference implementation for the revised fit, internal resampling and exploratory evaluation. The predictor implementation is a rounded equivalent of the fixed corrected fit; it is not a replacement for the analytical pipeline.
