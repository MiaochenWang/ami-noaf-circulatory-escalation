# Prediction of circulatory treatment escalation or death within 24 hours after documented new-onset atrial fibrillation or flutter in critically ill patients with acute myocardial infarction: a retrospective cohort study

Research code accompanying the revised manuscript by Mingquan Wang, Xiaoyu Zhou, Zifang Xiao and Haizhou Zhang.

## Data sources and scope

The analysis used **MIMIC-IV v3.0** (2008–2022; [PhysioNet](https://physionet.org/content/mimiciv/3.0/), DOI 10.13026/hxp0-hg59) and **eICU-CRD v2.0** (2014–2015; [PhysioNet](https://physionet.org/content/eicu-crd/2.0/), DOI 10.13026/C2WM1R). Individual credentialing and the applicable data use agreements are required. No patient-level data, individual predictions, identifiers, database dumps or R workspaces are included.

The revision workflow starts from the authorized, historically derived AMI–AF/AFL cohort and predictor tables and the relevant credentialed source tables. It audits eligibility, time alignment, vasoactive treatment and outcomes, generates local revision extracts, fits the fixed eight-predictor logistic specification in MIMIC-IV, evaluates it in eICU, and implements the reported revision and sensitivity analyses. The SQL requires the existing derived tables listed in [the prerequisites](docs/Code_prerequisites.md); it is not a standalone installation pipeline for a fresh raw-data database.

The fixed-model implementation and its aggregate parameters can be used without access to the individual records. It is provided for research and reproducibility, not clinical deployment. The original eICU data informed historical model comparison; the corrected eICU evaluation is exploratory rather than independent external validation. The fixed-specification bootstrap does not repeat the historical model-selection process.

## Repository contents

| Path | Purpose |
| --- | --- |
| sql/AMI_NOAF_EJMR_revision_master.sql | PostgreSQL Q0–Q5: metadata, cohort and chronology audit, source checks, local analytical extracts |
| R/AMI_NOAF_EJMR_revision_master.R | Q4 quality control, R1–R7 models, resampling, sensitivity analyses, clinical summaries and aggregate plotting data |
| R/EJMR_verify_local_fast.R | Fast numerical check of the fixed-model implementation using local Q4 extracts; no new bootstrap |
| model/predict_corrected_model.R | Fixed rounded model implementation using eight predictors |
| model/corrected_model_parameters.csv | 31 aggregate fitted and preprocessing parameters |
| validation/EJMR_local_verification_summary.csv | Aggregate numerical verification record from the authors' local R analysis |
| figures/draw_figures.py | Recreates the five main publication figures from the local aggregate R7 output |
| figures/cohort_flow_counts.csv | Audited aggregate cohort flow counts |
| archive/AMI_NOAF_original_analysis.R | Historical exploratory development and model-comparison code for methodological provenance; not the final corrected analysis |

The archived historical R script uses the earlier cohort definitions (739 and 215 stays) and local original core/extended exports. Its output is not the revised manuscript's results. Use the revision master for the reported corrected results.

## Running the corrected analysis

1. In an authorized PostgreSQL environment (the study used PostgreSQL 17), verify the release and existing table names. Execute the SQL in individual named blocks in the indicated database. Do not execute the entire SQL file on a single database. Q0 and Q1–Q3 are metadata and audit queries. Q4/Q5 exports contain restricted patient-level analytical records; see [the exact run order](docs/Code_prerequisites.md).
2. Put the authorized exports in a private directory **outside the repository**, using the specified filenames.
3. Use R 4.4.1. The revision master and numerical check use base R. From the repository root, open R and run:

       Sys.setenv(AMI_NOAF_DATA_DIR = "E:/private/AMI_NOAF_model")
       source("R/AMI_NOAF_EJMR_revision_master.R", encoding = "UTF-8")

   For a full rerun, use a fresh private analysis directory with the required inputs and no previously saved aggregate summaries. Existing cache controls reuse compatible completed summaries. The master writes Q4 quality-control, R1–R3, R4–R5, R6 and R7 summary CSV files in the private data directory; resampling may take time. The original random seeds and model/statistical definitions are unchanged. Historical archive execution is optional, requires the four original core/extended extracts and ggplot2 for plots, and is not required for the corrected analysis. Keep all resulting local RData files private.
4. To perform only the rapid implementation check (not a full rerun), run:

       source("R/EJMR_verify_local_fast.R", encoding = "UTF-8")

   This writes an aggregate verification CSV and R session information in the private data directory.
5. Regenerate figures with Python 3, NumPy, pandas and Matplotlib. The figure generation was checked using NumPy 2.3.5, pandas 2.2.3 and Matplotlib 3.10.8, with Liberation Sans font. From the repository root:

       python figures/draw_figures.py "E:/private/AMI_NOAF_model/R7_publication_summary.csv" "E:/private/AMI_NOAF_model/recreated_figures"

   PDF, SVG, PNG and TIFF versions are written to the specified output directory. Figures use aggregate R7 results; the drawing script does not refit models.

## Numerical verification

The corrected cohort contains 738 MIMIC-IV stays (243 events) and 212 eICU stays (39 events). The authors' local fixed-model implementation check in R 4.4.1 passed on all 950 stays. Rounded implementation probabilities agreed with locally refitted predictions (maximum absolute difference 8.91 × 10⁻⁹; mean 1.25 × 10⁻⁹). All 31 rounded parameter values and the four archived AUC/Brier point estimates passed the 10⁻⁶ tolerance. This verifies numerical agreement of the implementation, not a new independent validation cohort or an end-to-end rebuild from raw database tables.

| Cohort | AUC | Brier score |
| --- | ---: | ---: |
| MIMIC-IV (apparent) | 0.7699713181 | 0.1797327495 |
| eICU (exploratory) | 0.7077219505 | 0.1638914655 |

The repository retains the statistical and SQL algorithms; only local path configuration and documentation were adapted. Do not place restricted inputs or derived individual records into the repository, including commit history.
