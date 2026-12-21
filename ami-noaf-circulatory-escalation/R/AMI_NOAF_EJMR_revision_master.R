# AMI-NOAF EJMR revision -- single R master script
# Q4/QC plus R1-R6 and publication export: reproduction, fixed clinical benchmarks, resampling and sensitivity analyses.
# Revised 2026-12-20; run the whole script; no add-on packages required.
# This script reads local, pseudonymized candidate-level exports and sends no data.
# Set AMI_NOAF_DATA_DIR to the private directory containing the authorized SQL exports.
data_dir <- Sys.getenv("AMI_NOAF_DATA_DIR", unset = "")
if (!nzchar(data_dir) || !dir.exists(data_dir)) stop("Set AMI_NOAF_DATA_DIR to your authorized local data directory.", call. = FALSE)
data_dir <- normalizePath(data_dir, winslash = "/", mustWork = TRUE)
# Set TRUE only to intentionally re-run the completed R1-R3 bootstrap.
force_r13 <- FALSE
force_r45 <- FALSE
force_r6 <- FALSE

# ---- Q4_QC START ----
read_export <- function(filename) {
  p <- file.path(data_dir, filename)
  if (!file.exists(p)) stop("Missing local file: ", p, call. = FALSE)
  read.csv(p, check.names = FALSE, stringsAsFactors = FALSE,
           fileEncoding = "UTF-8-BOM", na.strings = c("", "NA", "NULL", "null"))
}
m4 <- read_export("MIMIC_NOAF_Q4.csv")
e4 <- read_export("eICU_NOAF_Q4.csv")
lab_path <- file.path(data_dir, "MIMIC_NOAF_Q4_LAB.csv")
lab4 <- if (file.exists(lab_path)) read_export("MIMIC_NOAF_Q4_LAB.csv") else NULL

required <- c("study_row_id", "original_included", "chronology_conflict",
  "outcome_escalation_24h", "outcome_treatment", "outcome_new", "outcome_dose",
  "outcome_add", "outcome_death", "original_support_flag", "index_rhythm",
  "remaining_icu_h", "age", "male", "hr_mean_pre6", "map_min_pre6",
  "bicarbonate_min_pre24", "wbc_max_pre24", "platelet_min_pre24",
  "vaso_agent_count_pre6", "map_adequate", "outcome_repeated_hypotension")
check_keys <- function(d, name) {
  absent <- setdiff(required, names(d))
  if (length(absent)) stop(name, " missing columns: ", paste(absent, collapse = ", "), call. = FALSE)
  if (anyNA(d$study_row_id) || anyDuplicated(d$study_row_id)) stop(name, " missing/duplicate study_row_id", call. = FALSE)
  if (anyNA(d$original_included) || !all(d$original_included %in% 0:1))
    stop(name, ": invalid original_included.", call. = FALSE)
  binary <- c("outcome_escalation_24h","outcome_treatment","outcome_new","outcome_dose","outcome_add","outcome_death","chronology_conflict")
  for (v in binary) if (anyNA(d[[v]]) || !all(d[[v]] %in% 0:1))
    stop(name, ": invalid label: ", v, call. = FALSE)
}
check_keys(m4, "MIMIC"); check_keys(e4, "eICU")
if (!is.null(lab4)) {
  if (!"study_row_id" %in% names(lab4) || anyNA(lab4$study_row_id) || anyDuplicated(lab4$study_row_id))
    stop("MIMIC lab file has invalid IDs.", call. = FALSE)
  if (!setequal(lab4$study_row_id, m4$study_row_id[m4$original_included == 1]))
    stop("MIMIC lab row ID set does not match the included cohort.", call. = FALSE)
  idx <- match(m4$study_row_id, lab4$study_row_id)
  for (v in setdiff(names(lab4), "study_row_id")) {
    if (v %in% names(m4)) stop("Duplicate lab column: ", v, call. = FALSE)
    m4[[v]] <- lab4[[v]][idx]
  }
}
# Primary features are strictly pre-index and fixed; never model post-index/RVR/death fields.
core8 <- c("age", "male", "hr_mean_pre6", "map_min_pre6", "bicarbonate_min_pre24",
           "wbc_max_pre24", "platelet_min_pre24", "vaso_agent_count_pre6")
qc <- list()
emit <- function(db, group, metric, n, denom = NA_integer_, detail = "") {
  n <- as.numeric(n); denom <- as.numeric(denom)
  qc[[length(qc) + 1L]] <<- data.frame(cohort = db, group = group, metric = metric, n = n,
    denominator = denom, percent = if (is.finite(denom) && denom > 0) round(100*n/denom, 2) else NA_real_,
    detail = detail, stringsAsFactors = FALSE)
}
count <- function(x) sum(x, na.rm = TRUE)
equal_num <- function(a,b) {
  (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & abs(a-b) <= 1e-6*pmax(1,abs(a),abs(b)))
}
summarize_db <- function(d, db, expected_n, expected_inc, expected_events) {
  i <- d[d$original_included == 1, , drop = FALSE]
  ex <- d[d$original_included == 0, , drop = FALSE]
  n <- nrow(i)
  emit(db,"cohort","rows_all_candidates",nrow(d),expected_n,"Expected frozen candidate count.")
  emit(db,"cohort","rows_original_included",n,expected_inc,"Expected frozen included count.")
  emit(db,"cohort","original_composite_events",count(i$outcome_escalation_24h==1),n,paste("Expected:",expected_events))
  emit(db,"cohort","rows_excluded",nrow(ex),nrow(d))
  emit(db,"cohort","excluded_recorded_treatment",count(ex$outcome_treatment==1),nrow(ex))
  emit(db,"cohort","chronology_conflict_all",count(d$chronology_conflict==1),nrow(d))
  emit(db,"cohort","chronology_conflict_included",count(i$chronology_conflict==1),n)
  good <- i$chronology_conflict==0
  emit(db,"cohort","included_without_conflict",count(good),n)
  emit(db,"cohort","events_without_conflict",count(i$outcome_escalation_24h[good]==1),count(good))
  rec_treatment <- as.integer(i$outcome_new==1 | i$outcome_dose==1 | i$outcome_add==1)
  rec_composite <- as.integer(rec_treatment==1 | i$outcome_death==1)
  emit(db,"cohort","component_OR_mismatch",count(rec_treatment!=i$outcome_treatment | rec_composite!=i$outcome_escalation_24h),n,"Expected 0.")
  for (v in c("outcome_new","outcome_dose","outcome_add","outcome_death","outcome_treatment"))
    emit(db,"components",v,count(i[[v]]==1),n)
  emit(db,"cohort","zero_recorded_support",count(i$original_support_flag==0),n)
  emit(db,"cohort","zero_support_composite_events",count(i$original_support_flag==0 & i$outcome_escalation_24h==1),count(i$original_support_flag==0))
  for (typ in sort(unique(i$index_rhythm))) {
    a <- !is.na(i$index_rhythm) & i$index_rhythm==typ
    emit(db,"index_rhythm",paste0(typ,": stays"),count(a),n)
    emit(db,"index_rhythm",paste0(typ,": events"),count(a & i$outcome_escalation_24h==1),count(a))
  }
  if ("index_rhythm_stored_by_index" %in% names(i))
    emit(db,"rhythm_timing","stored_by_charttime",count(i$index_rhythm_stored_by_index==1),n)
  for (v in core8) emit(db,"model_missing",v,count(is.na(i[[v]])),n)
  if ("first_treatment_record_h" %in% names(d)) {
    emit(db,"event_timing","all_candidate_recorded_treatment_with_reconstructed_time",
         count(d$outcome_treatment==1 & !is.na(d$first_treatment_record_h)),count(d$outcome_treatment==1))
    emit(db,"event_timing","included_recorded_treatment_with_reconstructed_time",
         count(i$outcome_treatment==1 & !is.na(i$first_treatment_record_h)),count(i$outcome_treatment==1))
  }
  for(v in intersect(c("hr_last_pre1","hr_near_index15","potassium_min_pre24","magnesium_min_pre24",
                      "lactate_max_pre24","ph_min_pre24","sofa_preindex","apache_iv","apache_iva","apache_ejectfx_raw"),
                    names(i))) emit(db,"coverage",v,count(!is.na(i[[v]])),n)
  if("hr_near_index15_offset_min" %in% names(i)) {
    a <- i$hr_near_index15_offset_min
    emit(db,"near_index_hr","nearest_before_index",count(a<0),count(!is.na(a)))
    emit(db,"near_index_hr","nearest_at_index",count(a==0),count(!is.na(a)))
    emit(db,"near_index_hr","nearest_after_index",count(a>0),count(!is.na(a)))
  }
  for (v in intersect(c("sofa_preindex","apache_iv","apache_iva"),names(i)))
    emit(db,"coverage_severity_index_ge24h",v,count(!is.na(i[[v]]) & i$index_after_first24h==1),count(i$index_after_first24h==1))
  if("apache_ejectfx_raw" %in% names(i)) {
    a <- i$apache_ejectfx_raw
    emit(db,"EF_raw","missing",count(is.na(a)),n)
    emit(db,"EF_raw","raw_values_le_0",count(a<=0),n)
    emit(db,"EF_raw","raw_values_gt0_le1",count(a>0 & a<=1),n)
    emit(db,"EF_raw","raw_values_gt1_le100",count(a>1 & a<=100),n)
    emit(db,"EF_raw","raw_values_gt100",count(a>100),n)
  }
  if("possible_stemi_flag" %in% names(i)) {
    emit(db,"MI_code","STEMI_only",count(i$possible_stemi_flag==1 & i$possible_nstemi_flag==0),n)
    emit(db,"MI_code","NSTEMI_only",count(i$possible_stemi_flag==0 & i$possible_nstemi_flag==1),n)
    emit(db,"MI_code","both_flags",count(i$possible_stemi_flag==1 & i$possible_nstemi_flag==1),n)
    emit(db,"MI_code","neither_or_missing",count(is.na(i$possible_stemi_flag) | is.na(i$possible_nstemi_flag) | (i$possible_stemi_flag==0 & i$possible_nstemi_flag==0)),n)
  }
  adequate <- i$map_adequate==1 & !is.na(i$map_adequate)
  emit(db,"objective_MAP","adequate_recorded_MAP",count(adequate),n)
  emit(db,"objective_MAP","objective_endpoint_available",count(!is.na(i$outcome_repeated_hypotension)),n)
  emit(db,"objective_MAP","repeated_documented_hypotension",count(i$outcome_repeated_hypotension==1),count(adequate))
  emit(db,"objective_MAP","recorded_low_run_outside_adequate_coverage",count(i$documented_low_run==1 & !adequate),count(!adequate))
  if("strict_dose_composite" %in% names(i)) {
    for (v in c("strict_dose","strict_dose_treatment","strict_dose_composite","strict_positive_treatment","strict_positive_composite"))
      emit(db,"eICU_documented_strict_endpoint",v,count(i[[v]]==1),count(!is.na(i[[v]])))
    emit(db,"eICU_documented_strict_endpoint","strict_dose_label_differs",count(i$strict_dose!=i$outcome_dose),n)
    emit(db,"eICU_documented_strict_endpoint","strict_dose_composite_differs",count(i$strict_dose_composite!=i$outcome_escalation_24h),n)
    emit(db,"eICU_documented_strict_endpoint","strict_positive_composite_differs",count(i$strict_positive_composite!=i$outcome_escalation_24h),n)
    emit(db,"eICU_documented_strict_endpoint","strict_positive_composite_missing",count(is.na(i$strict_positive_composite)),n)
    emit(db,"eICU_documented_strict_endpoint","positive_precount_differs",count(i$strict_pre_agent_count!=i$vaso_agent_count_pre6),n)
  }
  src <- c("src_bicarb","src_wbc","src_plt")
  con <- c("conservative_bicarb","conservative_wbc","conservative_plt")
  orig <- c("bicarbonate_min_pre24","wbc_max_pre24","platelet_min_pre24")
  if(all(c(src,con) %in% names(i))) {
    for(j in seq_along(src)) {
      emit(db,"lab_timing",paste0(src[j],": available"),count(!is.na(i[[src[j]]])),n)
      emit(db,"lab_timing",paste0(src[j],": source vs saved matches incl both missing"),count(equal_num(i[[src[j]]],i[[orig[j]]])),n)
      emit(db,"lab_timing",paste0(con[j],": available"),count(!is.na(i[[con[j]]])),n)
      emit(db,"lab_timing",paste0(con[j],": changed vs source"),count(!equal_num(i[[con[j]]],i[[src[j]]])),n)
    }
    for(v in intersect(c("lab_late_store_n","lab_unknown_store_n","lab_late_revision_n","lab_unknown_revision_n"),names(i))) {
      emit(db,"lab_timing",paste0(v,": stays with >=1"),count(i[[v]]>0),n)
    }
    if(all(c("lactate_last_pre6","lactate_first_post6") %in% names(i))) {
      emit(db,"lactate","paired_mmol_L_records",count(!is.na(i$lactate_last_pre6)&!is.na(i$lactate_first_post6)),n)
    }
  } else emit(db,"lab_timing","supplemental_source_lab_file_available",0,NA,"MIMIC lab block may be run separately if resources permit.")
}
summarize_db(m4,"MIMIC-IV",893,739,243)
summarize_db(e4,"eICU",246,215,40)
q4_qc <- do.call(rbind,qc)
out <- file.path(data_dir,"Q4_revision_QC.csv")
write.csv(q4_qc,out,row.names=FALSE,na="",fileEncoding="UTF-8")
print(subset(q4_qc, group %in% c("cohort","objective_MAP","eICU_documented_strict_endpoint")),row.names=FALSE)
cat("\nQC saved: ", out, "\nUpload only the aggregate Q4_revision_QC.csv, not patient-level files.\n",sep="")
# ---- Q4_QC END ----

# ---- R1_R3 START ----
# Revision-stage fixed candidate sets, not a new search for a better eICU AUC.
# All models trained only in MIMIC; original eICU was used in historical model selection.
# Original vs chronology-corrected patients are explicitly distinguished.
# The bootstrap repeats cleaning, medians, log transformations, scaling and logistic fitting
# for FIXED candidate sets. It cannot undo historical selection optimism.
set.seed(20261220)
B_internal <- 500L
B_cross <- 1000L
yvar <- "outcome_escalation_24h"
m_orig <- m4[m4$original_included == 1, , drop=FALSE]
e_orig <- e4[e4$original_included == 1, , drop=FALSE]
m_fix <- m_orig[m_orig$chronology_conflict == 0, , drop=FALSE]
e_fix <- e_orig[e_orig$chronology_conflict == 0, , drop=FALSE]
stopifnot(nrow(m_orig)==739L, sum(m_orig[[yvar]])==243L,
          nrow(e_orig)==215L, sum(e_orig[[yvar]])==40L,
          nrow(m_fix)==738L, sum(m_fix[[yvar]])==243L,
          nrow(e_fix)==212L, sum(e_fix[[yvar]])==39L)

# These are the EXACT ranges used in original Step 3 for the eight variables.
lower <- setNames(c(18,0,20,20,0,0,5,0),core8)
upper <- setNames(c(100,1,250,200,60,200,1500,10),core8)
log_vars <- c("wbc_max_pre24","platelet_min_pre24")
cont_vars <- setdiff(core8,"male")
candidates <- list(
  clinical_8=core8,
  no_vaso_7=setdiff(core8,"vaso_agent_count_pre6"),
  hemodynamic_5=c("age","male","hr_mean_pre6","map_min_pre6","vaso_agent_count_pre6"),
  hemodynamic_4=c("age","male","hr_mean_pre6","map_min_pre6"),
  vaso_only_1="vaso_agent_count_pre6"
)
pairs <- c("no_vaso_7","hemodynamic_5","hemodynamic_4","vaso_only_1")
clean8 <- function(d) {
  ans <- d[,core8,drop=FALSE]
  for(v in core8) {
    raw <- ans[[v]]
    x <- suppressWarnings(as.numeric(raw))
    if(any(!is.na(raw)&is.na(x))) stop("Nonnumeric data in ",v)
    bad <- !is.finite(x) | x < lower[[v]] | x > upper[[v]]
    if(v=="male") bad <- bad | !x %in% c(0,1)
    x[bad] <- NA_real_
    ans[[v]] <- x
  }
  ans
}
transform8 <- function(d,med) {
  for(v in core8) d[[v]][is.na(d[[v]])] <- med[[v]]
  for(v in log_vars) d[[v]] <- log1p(d[[v]])
  d
}
learn8 <- function(d) {
  x <- clean8(d)
  med <- vapply(x,median,numeric(1),na.rm=TRUE)
  if(any(!is.finite(med))) stop("All missing in training resample.")
  z <- transform8(x,med)
  mu <- vapply(z[cont_vars],mean,numeric(1))
  sig <- vapply(z[cont_vars],sd,numeric(1))
  sig[!is.finite(sig) | sig==0] <- 1
  list(med=med,mu=mu,sd=sig)
}
apply8 <- function(d,pp) {
  x <- transform8(clean8(d),pp$med)
  for(v in cont_vars) x[[v]] <- (x[[v]]-pp$mu[[v]])/pp$sd[[v]]
  stopifnot(all(is.finite(as.matrix(x))))
  x
}
design8 <- function(z,vars) cbind("(Intercept)"=1,as.matrix(z[,vars,drop=FALSE]))
safe_fit <- function(x,y) {
  if(length(unique(y))!=2L) return(NULL)
  f <- tryCatch(suppressWarnings(glm.fit(x=x,y=y,family=binomial(),control=glm.control(maxit=50))),
                error=function(e) NULL)
  if(is.null(f)||!isTRUE(f$converged)||any(!is.finite(f$coefficients))||isTRUE(f$boundary)) return(NULL)
  f$coefficients
}
fit_set <- function(train) {
  pp <- learn8(train)
  z <- apply8(train,pp)
  y <- train[[yvar]]
  beta <- lapply(candidates,function(v) safe_fit(design8(z,v),y))
  if(any(vapply(beta,is.null,logical(1)))) return(NULL)
  list(prep=pp,beta=beta,training_risk=mean(y))
}
pred_set <- function(obj,d) {
  z <- apply8(d,obj$prep)
  p <- lapply(names(candidates),function(nm) plogis(drop(design8(z,candidates[[nm]]) %*% obj$beta[[nm]])))
  names(p) <- names(candidates)
  as.data.frame(p,check.names=FALSE)
}
auc_rank <- function(y,p) {
  n1 <- sum(y==1); n0 <- sum(y==0)
  if(n1==0 || n0==0) return(NA_real_)
  (sum(rank(p,ties.method="average")[y==1])-n1*(n1+1)/2)/(n1*n0)
}
calibration <- function(y,p) {
  lp <- qlogis(pmin(pmax(p,1e-10),1-1e-10))
  if(length(unique(y))<2L) return(c(cal_intercept=NA_real_,cal_slope=NA_real_))
  fitc <- tryCatch(suppressWarnings(glm.fit(x=matrix(1,nrow=length(y),ncol=1),y=y,
                         offset=lp,family=binomial())),error=function(e) NULL)
  a <- if(!is.null(fitc)&&isTRUE(fitc$converged)&&!isTRUE(fitc$boundary)) unname(fitc$coefficients[1]) else NA_real_
  b <- safe_fit(cbind(1,lp),y)
  c(cal_intercept=a,cal_slope=if(is.null(b)) NA_real_ else unname(b[2]))
}
metrics8 <- function(y,p,cal=TRUE) {
  ans <- c(auc=auc_rank(y,p),brier=mean((y-p)^2),mean_pred=mean(p),event_rate=mean(y))
  if(cal) ans <- c(ans,calibration(y,p))
  ans
}
perf_set <- function(y,pr,cal=TRUE) {
  t(vapply(pr,function(p) metrics8(y,p,cal),numeric(if(cal) 6L else 4L)))
}

# Small, single long-format result file; no patient-level outputs.
rr <- list()
report <- function(section,cohort,analysis,model,metric,estimate,n=NA_integer_,events=NA_integer_,
                   comparator="",lower=NA_real_,upper=NA_real_,iterations=NA_integer_,note="") {
  rr[[length(rr)+1L]] <<- data.frame(section=section,cohort=cohort,analysis=analysis,
    model=model,comparator=comparator,n=n,events=events,metric=metric,
    estimate=as.numeric(estimate),lower=as.numeric(lower),upper=as.numeric(upper),
    iterations=iterations,note=note,stringsAsFactors=FALSE)
}
report_matrix <- function(a,sec,db,analysis,d,note="") {
  for(nm in rownames(a)) for(k in colnames(a))
    report(sec,db,analysis,nm,k,a[nm,k],nrow(d),sum(d[[yvar]]),note=note)
}
report_deltas <- function(a,sec,db,analysis,d,note="") {
  for(nm in pairs) for(k in c("auc","brier"))
    report(sec,db,analysis,"clinical_8",paste0("delta_",k),a["clinical_8",k]-a[nm,k],
           nrow(d),sum(d[[yvar]]),comparator=nm,note=note)
}
orig_fit <- fit_set(m_orig)
fix_fit <- fit_set(m_fix)
if(is.null(orig_fit)||is.null(fix_fit)) stop("At least one fixed candidate failed to fit.")
old_beta <- c(-0.6434415122,0.1694258481,-0.2937162926,0.2970265515,
             -0.3641761231,-0.2816753713,0.2435262245,-0.2117445070,0.5530995002)
max_beta_diff <- max(abs(unname(orig_fit$beta$clinical_8)-old_beta))
report("R1","MIMIC-IV","frozen_original","clinical_8","max_abs_coefficient_difference",
       max_beta_diff,nrow(m_orig),sum(m_orig[[yvar]]),note="Expected < 0.00001 with archived coefficients.")
pmo <- pred_set(orig_fit,m_orig); peo <- pred_set(orig_fit,e_orig)
p_original_m <- perf_set(m_orig[[yvar]],pmo); p_original_e <- perf_set(e_orig[[yvar]],peo)
report_matrix(p_original_m,"R1","MIMIC-IV","frozen_original_apparent",m_orig)
report_matrix(p_original_e,"R1","eICU","frozen_original_exploratory",e_orig)
max_auc_brier_diff <- max(abs(c(p_original_m["clinical_8",c("auc","brier")],
                               p_original_e["clinical_8",c("auc","brier")])-
                               c(0.770,0.180,0.700,0.165)))
report("R1","both","frozen_original","clinical_8","max_abs_rounded_auc_brier_difference",max_auc_brier_diff,
       note="Reference statistics rounded to 3 decimals.")
for(db in c("MIMIC-IV","eICU")) {
  d <- if(db=="MIMIC-IV") m_orig else e_orig
  xx <- clean8(d); cc <- complete.cases(xx)
  report("R1",db,"frozen_original","clinical_8","complete_case_n",sum(cc),nrow(d),sum(d[[yvar]]))
  report("R1",db,"frozen_original","clinical_8","complete_case_events",sum(d[[yvar]][cc]),sum(cc),sum(d[[yvar]]))
}
# Stop if frozen model is not reproduced, save only aggregate diagnostics for investigation.
out_r13 <- file.path(data_dir,"R1_R3_revision_summary.csv")
write_rr <- function() {
  a <- do.call(rbind,rr)
  for(v in c("estimate","lower","upper")) a[[v]] <- round(a[[v]],8)
  write.csv(a,out_r13,row.names=FALSE,na="",fileEncoding="UTF-8")
  invisible(a)
}
if(!is.finite(max_beta_diff)||max_beta_diff>1e-5||max_auc_brier_diff>0.001) {
  write_rr()
  stop("Original results do not reproduce. Upload aggregate R1_R3_revision_summary.csv before proceeding.")
}
# Frozen original model evaluated again after removing chronology conflicts (no refit).
report_matrix(perf_set(m_fix[[yvar]],pred_set(orig_fit,m_fix)),"R1","MIMIC-IV","frozen_model_clean_subset",m_fix,
              "Same development cohort subset; not independent.")
report_matrix(perf_set(e_fix[[yvar]],pred_set(orig_fit,e_fix)),"R1","eICU","frozen_model_clean_subset",e_fix,
              "Fixed original fit, exploratory evaluation.")

# R2: all candidate models refitted in cleaned MIMIC and applied unchanged to cleaned eICU.
pm <- pred_set(fix_fit,m_fix); pe <- pred_set(fix_fit,e_fix)
ym <- m_fix[[yvar]]; ye <- e_fix[[yvar]]
am <- perf_set(ym,pm); ae <- perf_set(ye,pe)
report_matrix(am,"R2","MIMIC-IV","clean_refit_apparent",m_fix)
report_matrix(ae,"R2","eICU","clean_refit_exploratory",e_fix)
report_deltas(am,"R2","MIMIC-IV","clean_refit_apparent",m_fix)
report_deltas(ae,"R2","eICU","clean_refit_exploratory",e_fix)
for(db in c("MIMIC-IV","eICU")) {
  d <- if(db=="MIMIC-IV") m_fix else e_fix
  yy <- d[[yvar]]
  report("R2",db,"clean_refit","MIMIC_prevalence_constant","brier",mean((yy-fix_fit$training_risk)^2),length(yy),sum(yy))
  report("R2",db,"clean_refit","evaluation_prevalence_constant","brier",mean((yy-mean(yy))^2),length(yy),sum(yy),
         note="Descriptive reference using evaluation outcomes; not deployable.")
}

# Do not repeat validated bootstrap output unless requested.
prior_r13 <- if(file.exists(out_r13)) tryCatch(read.csv(out_r13,check.names=FALSE),error=function(e) NULL) else NULL
prior_ok <- !is.null(prior_r13) && all(c("section","analysis","metric","estimate","iterations")%in%names(prior_r13)) &&
  any(prior_r13$section=="R3A"&prior_r13$metric=="valid_iterations"&prior_r13$estimate==B_internal,na.rm=TRUE) &&
  any(prior_r13$section=="R3B"&prior_r13$metric=="auc"&prior_r13$iterations==B_cross,na.rm=TRUE)
if(force_r13 || !prior_ok) {
# R3A: paired patient bootstrap, entire fixed-candidate preprocessing repeated.
# Use the same draw for all five candidates; no eICU information enters model fitting.
kint <- c("auc","brier","cal_intercept","cal_slope")
opt <- array(NA_real_,dim=c(B_internal,length(candidates),length(kint)),
             dimnames=list(NULL,names(candidates),kint))
for(b in seq_len(B_internal)) {
  i <- sample.int(nrow(m_fix),replace=TRUE)
  tb <- m_fix[i,,drop=FALSE]
  obj <- tryCatch(fit_set(tb),error=function(e) NULL)
  if(is.null(obj)) next
  pb <- pred_set(obj,tb); pt <- pred_set(obj,m_fix)
  aa <- perf_set(tb[[yvar]],pb)[,kint,drop=FALSE]
  tt <- perf_set(ym,pt)[,kint,drop=FALSE]
  if(all(is.finite(aa))&&all(is.finite(tt))) opt[b,,] <- aa-tt
  if(b%%100L==0L) cat("Internal bootstrap:",b,"/",B_internal,"\n")
}
valid <- which(apply(is.finite(opt),1,all))
if(length(valid)<0.9*B_internal) warning("Internal bootstrap valid proportion <90%; inspect output.")
report("R3A","MIMIC-IV","fixed_candidates_bootstrap","all","valid_iterations",length(valid),
       nrow(m_fix),sum(ym),iterations=B_internal,note="All candidates and calibration metrics valid in same draw.")
if(length(valid)>0L) {
  optimism <- apply(opt[valid,,,drop=FALSE],c(2,3),mean)
  corrected <- am[,kint,drop=FALSE]-optimism
  report_matrix(optimism,"R3A","MIMIC-IV","mean_optimism",m_fix)
  report_matrix(corrected,"R3A","MIMIC-IV","optimism_corrected",m_fix,
                "Conditional on fixed candidate sets; historical cross-database selection not repeated.")
  report_deltas(corrected,"R3A","MIMIC-IV","optimism_corrected_paired",m_fix,
                "Paired point difference, not a confidence interval. Positive delta_AUC / negative delta_Brier favors 8-variable.")
}
# R3B: paired cross-database CI conditional on the MIMIC fit.
# Resample hospitals as clusters when all existing cluster keys are available, otherwise patients.
# All source model predictions are held fixed; no re-selection or local recalibration.
use_cluster <- "hospital_cluster" %in% names(e_fix) &&
               all(!is.na(e_fix$hospital_cluster)) &&
               length(unique(e_fix$hospital_cluster))>=10L
cluster_list <- if(use_cluster) split(seq_len(nrow(e_fix)),e_fix$hospital_cluster) else
                as.list(seq_len(nrow(e_fix)))
cluster_mode <- if(use_cluster) "hospital_cluster_bootstrap" else "patient_bootstrap_fallback"
report("R3B","eICU",cluster_mode,"all","resampling_units",length(cluster_list),nrow(e_fix),sum(ye),
       note="Fixed-model exploratory cross-database intervals; conditional on fitted model.")
set.seed(20261221)
kext <- c("auc","brier","mean_pred","event_rate","cal_intercept","cal_slope")
ext <- array(NA_real_,dim=c(B_cross,length(candidates),length(kext)),
             dimnames=list(NULL,names(candidates),kext))
for(b in seq_len(B_cross)) {
  idx <- unlist(cluster_list[sample.int(length(cluster_list),replace=TRUE)],use.names=FALSE)
  if(length(unique(ye[idx]))<2L) next
  ext[b,,] <- perf_set(ye[idx],pe[idx,,drop=FALSE])[,kext,drop=FALSE]
}
get_ci <- function(v) {
  v <- v[is.finite(v)]
  if(length(v)<0.90*B_cross) return(c(lo=NA_real_,hi=NA_real_,valid=length(v)))
  c(lo=unname(quantile(v,0.025)),hi=unname(quantile(v,0.975)),valid=length(v))
}
for(nm in names(candidates)) for(k in kext) {
  ci <- get_ci(ext[,nm,k])
  report("R3B","eICU",cluster_mode,nm,k,ae[nm,k],nrow(e_fix),sum(ye),
         lower=ci["lo"],upper=ci["hi"],iterations=ci["valid"],
         note="Percentile interval; fixed MIMIC estimates, exploratory reused eICU.")
}
for(nm in pairs) for(k in c("auc","brier")) {
  ci <- get_ci(ext[,"clinical_8",k]-ext[,nm,k])
  report("R3B","eICU",cluster_mode,"clinical_8",paste0("delta_",k),
         ae["clinical_8",k]-ae[nm,k],nrow(e_fix),sum(ye),comparator=nm,
         lower=ci["lo"],upper=ci["hi"],iterations=ci["valid"],
         note="Same resampling draws; positive delta_AUC / negative delta_Brier favors 8-variable.")
}

r1_r3_summary <- write_rr()
cat("\n===== R1-R3 key results =====\n")
print(subset(r1_r3_summary,
  (section=="R1"&metric=="max_abs_coefficient_difference") |
  (section=="R3A"&analysis=="optimism_corrected"&metric%in%c("auc","brier")) |
  (section=="R3B"&metric%in%c("auc","brier","delta_auc","delta_brier"))),
  row.names=FALSE)
cat("\nAggregate saved: ",out_r13,"\nUpload R1_R3_revision_summary.csv only.\n",sep="")
} else {
  r1_r3_summary <- prior_r13
  cat("\nR1-R3 existing result retained. Set force_r13 <- TRUE for a fresh run.\n")
}
# ---- R1_R3 END ----

# ---- R4_R5 START ----
# Review-stage sensitivity analyses. No new candidate search or eICU re-fitting.
# For new endpoints use unchanged composite-outcome predictions as ranking scores.
# Subgroup estimates in MIMIC are apparent; hospital-resampling eICU intervals
# are conditional on the MIMIC fit and historical external model selection.
out_r45 <- file.path(data_dir,"R4_R5_revision_summary.csv")
prior_r45 <- if(file.exists(out_r45)) tryCatch(read.csv(out_r45,check.names=FALSE),error=function(e) NULL) else NULL
prior45_ok <- !is.null(prior_r45) && all(c("section","cohort","analysis","metric","estimate","n","events")%in%names(prior_r45)) &&
  any(prior_r45$analysis=="clean_refit_parameters" & prior_r45$cohort=="MIMIC-IV" & prior_r45$n==738 & prior_r45$events==243,na.rm=TRUE) &&
  any(prior_r45$analysis=="outcome_treatment" & prior_r45$cohort=="eICU" & prior_r45$n==212,na.rm=TRUE) &&
  any(prior_r45$analysis=="conservative_laboratory_bootstrap" & prior_r45$metric=="optimism_corrected_auc",na.rm=TRUE)
if(force_r45 || !prior45_ok) {
rr <- list()
B_sensitivity <- 1000L
set.seed(20261222)
write_r45 <- function() {
  a <- do.call(rbind,rr)
  for(v in c("estimate","lower","upper")) a[[v]] <- round(a[[v]],8)
  write.csv(a,out_r45,row.names=FALSE,na="",fileEncoding="UTF-8")
  invisible(a)
}
ci45 <- function(v,attempted=B_sensitivity) {
  v <- v[is.finite(v)]
  if(length(v)<0.90*attempted) return(c(lo=NA_real_,hi=NA_real_,valid=length(v)))
  c(lo=unname(quantile(v,0.025)),hi=unname(quantile(v,0.975)),valid=length(v))
}
idx_units <- function(d,db) {
  if(db=="eICU" && "hospital_cluster" %in% names(d) &&
     all(!is.na(d$hospital_cluster)) && length(unique(d$hospital_cluster))>=10L)
    list(groups=split(seq_len(nrow(d)),d$hospital_cluster),name="hospital cluster bootstrap") else
    list(groups=as.list(seq_len(nrow(d))),name=if(db=="eICU") "patient bootstrap (cluster unavailable/few)" else "patient bootstrap")
}
# All comparisons paired on identical patients and the same resampling draws.
# CI only for AUC/Brier and only if >=10 events/non-events; not a sufficiency rule.
evaluate_scores <- function(d,pr,db,analysis,endpoint=yvar,section="R4",
                            probability_metrics=TRUE,paired=FALSE,note="") {
  stopifnot(nrow(d)==nrow(pr),endpoint %in% names(d))
  ok <- !is.na(d[[endpoint]]) & complete.cases(pr)
  d <- d[ok,,drop=FALSE]; pr <- pr[ok,,drop=FALSE]
  y <- d[[endpoint]]
  if(!all(y %in% 0:1)) stop("Invalid endpoint in ",analysis)
  n <- length(y); ev <- sum(y)
  report(section,db,analysis,"all","eligible_n",n,n,ev,note=note)
  if(n==0) return(invisible(NULL))
  report(section,db,analysis,"all","event_rate",mean(y),n,ev,note=note)
  point <- function(y,p) {
    if(probability_metrics) metrics8(y,p) else c(auc=auc_rank(y,p))
  }
  pp <- do.call(rbind,lapply(pr,function(p) point(y,p)))
  # Ensure explicit names even with one score or one metric.
  rownames(pp) <- names(pr)
  colnames(pp) <- if(probability_metrics) c("auc","brier","mean_pred","event_rate","cal_intercept","cal_slope") else "auc"
  mk <- if(probability_metrics)c("auc","brier") else "auc"
  sim <- array(NA_real_,dim=c(B_sensitivity,ncol(pr),length(mk)),
               dimnames=list(NULL,names(pr),mk))
  use_ci <- min(ev,n-ev)>=10L
  units <- idx_units(d,db)
  if(use_ci) {
    for(b in seq_len(B_sensitivity)) {
      j <- unlist(units$groups[sample.int(length(units$groups),replace=TRUE)],use.names=FALSE)
      yy <- y[j]
      if(length(unique(yy))<2L) next
      for(nm in names(pr)) {
        p <- pr[[nm]][j]
        sim[b,nm,"auc"] <- auc_rank(yy,p)
        if(probability_metrics) sim[b,nm,"brier"] <- mean((yy-p)^2)
      }
    }
  }
  infonote <- paste(note,if(use_ci) paste("Conditional",units$name,"intervals for AUC/Brier only.") else
                       "Small event/non-event count: point estimates only.")
  for(nm in names(pr)) for(k in colnames(pp)) {
    ci <- if(use_ci && k %in% mk) ci45(sim[,nm,k]) else c(lo=NA_real_,hi=NA_real_,valid=NA_real_)
    report(section,db,analysis,nm,k,pp[nm,k],n,ev,lower=ci["lo"],upper=ci["hi"],
           iterations=ci["valid"],note=infonote)
  }
  if(paired && ncol(pr)>1L) {
    base <- names(pr)[1]
    for(nm in names(pr)[-1]) for(k in mk) {
      ci <- if(use_ci) ci45(sim[,base,k]-sim[,nm,k]) else c(lo=NA_real_,hi=NA_real_,valid=NA_real_)
      report(section,db,analysis,base,paste0("delta_",k),pp[base,k]-pp[nm,k],n,ev,
             comparator=nm,lower=ci["lo"],upper=ci["hi"],iterations=ci["valid"],note=infonote)
    }
  }
  invisible(pp)
}
cohorts45 <- list("MIMIC-IV"=m_fix,"eICU"=e_fix)
preds45 <- list("MIMIC-IV"=pm,"eICU"=pe)
sub_scores <- c("clinical_8","no_vaso_7","vaso_only_1")
for(db in names(cohorts45)) {
  d <- cohorts45[[db]]; p <- preds45[[db]]; n <- nrow(d); y <- d[[yvar]]
  note_same <- if(db=="MIMIC-IV") "Development-subset apparent performance, fixed score." else "Exploratory cross-database subset, fixed MIMIC score."
  # Outcome components (overlap permitted) and mutually exclusive groups.
  for(v in c("outcome_new","outcome_dose","outcome_add","outcome_treatment","outcome_death"))
    report("R4",db,"component_counts","all",v,sum(d[[v]]==1),n,sum(y),note="Individual components may overlap.")
  tt <- d$outcome_treatment==1; dd <- d$outcome_death==1
  mutually <- list(treatment_only=tt&!dd,death_only=!tt&dd,both=tt&dd,neither=!tt&!dd)
  stopifnot(sum(vapply(mutually,sum,numeric(1)))==n)
  for(nm in names(mutually)) report("R4",db,"mutually_exclusive_components","all",nm,sum(mutually[[nm]]),n,sum(y))
  both <- tt&dd
  t <- d$first_treatment_record_h; de <- d$death_record_h
  known <- both & is.finite(t)&is.finite(de)
  for(nm in c("treatment_before_death","treatment_at_death","treatment_after_death","unknown_order")) {
    value <- switch(nm,treatment_before_death=sum(known & t<de,na.rm=TRUE),
      treatment_at_death=sum(known & t==de,na.rm=TRUE),
      treatment_after_death=sum(known & t>de,na.rm=TRUE),unknown_order=sum(both&!known))
    report("R4",db,"overlap_event_order","all",nm,value,sum(both),sum(both),
      note=if(db=="eICU") "Hospital discharge death proxy and partial timing reconstruction." else "Recorded death time and reconstructed first treatment record.")
  }
  # Original fixed predictions against individual/alternative endpoints: discrimination only.
  for(v in c("outcome_treatment","outcome_death","outcome_repeated_hypotension")) {
    evaluate_scores(d,p[,sub_scores,drop=FALSE],db,v,endpoint=v,
      probability_metrics=FALSE,paired=TRUE,
      note=paste("Unchanged composite score; ranking against a different endpoint, not calibrated probability.",note_same))
  }
  # MAP coverage selection: report original outcome rates among those with/without sufficient MAP.
  for(g in c("adequate_MAP","inadequate_MAP")) {
    k <- if(g=="adequate_MAP") !is.na(d$outcome_repeated_hypotension) else is.na(d$outcome_repeated_hypotension)
    report("R4",db,"MAP_coverage","all",g,sum(k),n,sum(y[k]),note="Events column: original composite in this coverage stratum.")
    if(sum(k)>0) report("R4",db,"MAP_coverage","all",paste0(g,"_composite_rate"),mean(y[k]),sum(k),sum(y[k]))
  }
  k <- !is.na(d$outcome_repeated_hypotension)
  # Original composite also evaluated on the same MAP-observed subset to contextualize case mix.
  evaluate_scores(d[k,,drop=FALSE],p[k,sub_scores,drop=FALSE],db,"composite_in_MAP_observed",
    paired=FALSE,note=note_same)
  for(v in c(0L,1L)) for(z in c(0L,1L)) {
    ct <- sum(k & y==v & d$outcome_repeated_hypotension==z,na.rm=TRUE)
    report("R4",db,"MAP_vs_composite","all",paste0("composite_",v,"_MAP_",z),ct,sum(k),sum(y[k]))
  }
  # Subgroups retain full-cohort model coefficients; no subgroup model development.
  groups <- list(zero_preindex_support=d$original_support_flag==0,
                 any_preindex_support=d$original_support_flag==1,
                 AF_text_only=d$index_rhythm=="AF text only")
  for(g in names(groups)) {
    a <- which(!is.na(groups[[g]]) & groups[[g]])
    evaluate_scores(d[a,,drop=FALSE],p[a,sub_scores,drop=FALSE],db,g,
      paired=TRUE,note=note_same)
  }
  # Rhythm categories: counts, not separate AFL models with sparse events.
  for(g in sort(unique(as.character(d$index_rhythm[!is.na(d$index_rhythm)])))) {
    a <- which(!is.na(d$index_rhythm)&d$index_rhythm==g)
    report("R4",db,"rhythm_categories","all",g,length(a),n,sum(y[a]))
    if(length(a)>0) report("R4",db,"rhythm_categories","all",paste0(g,"_event_rate"),mean(y[a]),length(a),sum(y[a]))
  }
}
# eICU stricter endpoints: same score (AUC only), no claims of adjudicated truth.
for(v in c("strict_dose_composite","strict_positive_composite",
           "strict_dose_treatment","strict_positive_treatment")) {
  evaluate_scores(e_fix,pe[,sub_scores,drop=FALSE],"eICU",v,endpoint=v,
    probability_metrics=FALSE,paired=TRUE,note="Alternative documented endpoint. Fixed MIMIC score; not independent validation.")
}
# Additional positive-rate definition applied to BOTH eICU exposure input and endpoint.
est <- e_fix
est$vaso_agent_count_pre6 <- est$strict_pre_agent_count
ps <- pred_set(fix_fit,est)
evaluate_scores(est,data.frame(clinical_8_strict_input=ps$clinical_8,clinical_8_original_input=pe$clinical_8),
  "eICU","strict_positive_endpoint_and_exposure",endpoint="strict_positive_composite",
  probability_metrics=FALSE,paired=TRUE,note="Substitution of explicit positive-rate exposure in fixed model. No eICU refit.")

# Candidate-level observation-window sensitivity (MIMIC only).
# All eligible non-conflicting candidate stays; in-ICU recorded escalation before
# discharge/death/24h. ICU exit or death closes observation, not assumed event-free in hospital.
mc <- m4[m4$chronology_conflict==0,,drop=FALSE]
tt <- mc$first_treatment_record_h; dd <- mc$death_record_h; ex <- mc$remaining_icu_h
de <- ifelse(is.finite(dd),dd,Inf)
ends <- pmin(ex,de,24)
yes <- mc$outcome_treatment==1
bad <- !is.finite(ex)|ex<0| (mc$outcome_death==1 & !is.finite(dd)) |
       (is.finite(dd)&dd<0) | (yes & (!is.finite(tt)|tt<0|tt>ends+1e-8))
bad[is.na(bad)] <- TRUE
report("R4","MIMIC-IV","all_candidate_observation","all","n_unusable_event_timing",sum(bad),nrow(mc),sum(mc$outcome_treatment))
if(!any(bad)) {
  # No loss before observed ICU exit/death; proportions at horizons count competing events.
  state <- ifelse(yes,"recorded_treatment",ifelse(de<=ex & de<=24,"death_before_treatment",
                  ifelse(ex<24,"ICU_exit_before_treatment","no_recorded_treatment_at_24h")))
  time <- ifelse(yes,tt,ends)
  for(h in c(6,12,24)) for(k in c("recorded_treatment","death_before_treatment","ICU_exit_before_treatment")) {
    ct <- sum(state==k & time<=h)
    report("R4","MIMIC-IV","all_candidate_observation","all",paste0(k,"_",h,"h_n"),ct,nrow(mc),sum(yes),
      note="All non-conflicting candidates; descriptive competing observed states, not whole-hospital endpoint.")
    report("R4","MIMIC-IV","all_candidate_observation","all",paste0(k,"_",h,"h_fraction"),ct/nrow(mc),nrow(mc),sum(yes))
  }
} else report("R4","MIMIC-IV","all_candidate_observation","all","timed_analysis_not_run",1,nrow(mc),sum(yes),
              note="Timing inconsistency: do not silently classify invalid observations.")
# eICU reconstruction incomplete, and death proxy is not exact: report coverage only.
ec <- e4[e4$chronology_conflict==0,,drop=FALSE]
report("R4","eICU","all_candidate_observation","all","reconstructed_treatment_times",
       sum(ec$outcome_treatment==1&is.finite(ec$first_treatment_record_h)),sum(ec$outcome_treatment),sum(ec$outcome_treatment),
       note="No timed competing-state estimate due to incomplete reconstruction and death-time proxy.")

# R5: Missingness and timestamp sensitivity, retaining the fixed eight-variable specification.
# Internal bootstrap fits all preprocessing afresh. Only one model per repeat.
fit8_only <- function(d) {
  pp <- learn8(d); z <- apply8(d,pp)
  bb <- safe_fit(design8(z,core8),d[[yvar]])
  if(is.null(bb)) return(NULL)
  list(prep=pp,beta=bb)
}
pred8_only <- function(obj,d) plogis(drop(design8(apply8(d,obj$prep),core8)%*%obj$beta))
internal8 <- function(d,obj,analysis,B=300L) {
  y <- d[[yvar]]
  ks <- c("auc","brier","cal_intercept","cal_slope")
  apparent <- metrics8(y,pred8_only(obj,d))[ks]
  opt1 <- matrix(NA_real_,B,length(ks),dimnames=list(NULL,ks))
  for(b in seq_len(B)) {
    j <- sample.int(nrow(d),replace=TRUE); tb <- d[j,,drop=FALSE]
    o <- tryCatch(fit8_only(tb),error=function(e) NULL)
    if(is.null(o)) next
    a <- metrics8(tb[[yvar]],pred8_only(o,tb))[ks]
    t <- metrics8(y,pred8_only(o,d))[ks]
    if(all(is.finite(a)) && all(is.finite(t))) opt1[b,] <- a-t
  }
  good <- complete.cases(opt1)
  report("R5","MIMIC-IV",analysis,"clinical_8","valid_iterations",sum(good),nrow(d),sum(y),iterations=B)
  if(sum(good)>=0.90*B) {
    v <- apparent-colMeans(opt1[good,,drop=FALSE])
    for(k in ks) report("R5","MIMIC-IV",analysis,"clinical_8",paste0("optimism_corrected_",k),v[k],
      nrow(d),sum(y),note="300 iterations; full preprocessing, fixed feature set.")
    return(invisible(v))
  }
  invisible(NULL)
}
# Complete-case analysis: compare fixed median-imputed model on exactly the same rows
# with a model trained only among complete cases in MIMIC. No eICU re-fit.
complete_m <- complete.cases(clean8(m_fix)); complete_e <- complete.cases(clean8(e_fix))
cm <- m_fix[complete_m,,drop=FALSE]; ce <- e_fix[complete_e,,drop=FALSE]
for(db in names(cohorts45)) {
  d <- cohorts45[[db]]; y <- d[[yvar]]; xx <- clean8(d); cc <- complete.cases(xx)
  for(g in c("complete","incomplete")) {
    k <- if(g=="complete") cc else !cc
    report("R5",db,"missingness","all",paste0(g,"_n"),sum(k),nrow(d),sum(y[k]))
    if(any(k)) report("R5",db,"missingness","all",paste0(g,"_composite_rate"),mean(y[k]),sum(k),sum(y[k]))
  }
  for(v in core8) {
    for(g in c(0L,1L)) {
      k <- y==g
      report("R5",db,"missingness_by_outcome","all",paste0(v,"_outcome_",g),
        sum(is.na(xx[[v]][k])),sum(k),sum(y[k]),
        note="Out-of-range values set missing; estimate is missing count.")
    }
  }
}
ccfit <- fit8_only(cm)
if(is.null(ccfit)) stop("Complete-case fit failed.")
evaluate_scores(cm,data.frame(complete_case_refit=pred8_only(ccfit,cm),original_imputed_fit=pm$clinical_8[complete_m]),
  "MIMIC-IV","complete_case_same_subset",section="R5",paired=TRUE,note="Apparent development subset; compare same rows.")
evaluate_scores(ce,data.frame(complete_case_refit=pred8_only(ccfit,ce),original_imputed_fit=pe$clinical_8[complete_e]),
  "eICU","complete_case_same_subset",section="R5",paired=TRUE,note="Exploratory fixed MIMIC fits; same complete-case subset.")
set.seed(20261223)
internal8(cm,ccfit,"complete_case_bootstrap")

# Three laboratory features: conservative recorded availability.
# MIMIC storetime <= record index; eICU last revision offset < index is a conservative
# proxy, not proof of first availability. No later predictor information added.
labcols <- c("conservative_bicarb","conservative_wbc","conservative_plt")
substitute_labs <- function(d) {
  for(j in seq_along(labcols)) d[[c("bicarbonate_min_pre24","wbc_max_pre24","platelet_min_pre24")[j]]] <- d[[labcols[j]]]
  d
}
if(all(labcols%in%names(m_fix)) && all(labcols%in%names(e_fix))) {
  ml <- substitute_labs(m_fix); el <- substitute_labs(e_fix)
  lf <- fit8_only(ml)
  if(is.null(lf)) stop("Conservative laboratory model failed.")
  for(db in names(cohorts45)) {
    dl <- if(db=="MIMIC-IV") ml else el
    do <- cohorts45[[db]]; po <- preds45[[db]]$clinical_8
    f0 <- pred_set(fix_fit,dl)$clinical_8; f1 <- pred8_only(lf,dl)
    evaluate_scores(do,data.frame(conservative_refit=f1,conservative_inputs_frozen_fit=f0,original_fit=po),
      db,"conservative_laboratory_timing",section="R5",paired=TRUE,
      note=paste(if(db=="MIMIC-IV") "Apparent." else "Exploratory.",
                 "Result-storage/revision restriction; still not proof of real-time AF/AFL onset."))
  }
  set.seed(20261224)
  internal8(ml,lf,"conservative_laboratory_bootstrap")
} else report("R5","MIMIC-IV","conservative_laboratory_timing","all","unavailable",1,
              note="Run optional Q4 MIMIC laboratory block to enable.")

# SOFA/APACHE raw scores as rank comparators, not composite-endpoint probabilities.
# MIMIC recent pre-index SOFA; eICU first-day APACHE only after >=24h index.
# MIMIC comparison with development-fitted risk is apparent and not a fair final
# out-of-sample superiority claim; report as a descriptive matched-subset check.
for(db in names(cohorts45)) {
  d <- cohorts45[[db]]; p <- preds45[[db]]
  if(db=="MIMIC-IV" && "sofa_preindex"%in%names(d)) {
    k <- is.finite(d$sofa_preindex)&is.finite(d$sofa_lag_min)&d$sofa_lag_min>=0&d$sofa_lag_min<=360
    evaluate_scores(d[k,,drop=FALSE],data.frame(clinical_8=p$clinical_8[k],SOFA_preindex=d$sofa_preindex[k]),
      db,"severity_score_rank_comparison",section="R5",probability_metrics=FALSE,paired=TRUE,
      note="Recent trailing pre-index SOFA, same subset. MIMIC apparent model discrimination only.")
    ds <- d[k,,drop=FALSE]
    sf <- fit8_only(ds)
    if(!is.null(sf)) {
      set.seed(20261225)
      corrected <- internal8(ds,sf,"SOFA_matched_subset_bootstrap")
      raw_auc <- auc_rank(ds[[yvar]],ds$sofa_preindex)
      if(!is.null(corrected)) report("R5",db,"SOFA_matched_subset_bootstrap","clinical_8","delta_auc",
        corrected["auc"]-raw_auc,nrow(ds),sum(ds[[yvar]]),comparator="SOFA_preindex",
        note="Optimism-corrected fixed eight-variable fit on same SOFA-available subset minus prespecified raw SOFA ranking. Point difference only.")
    }
  }
  if(db=="eICU" && "apache_iv"%in%names(d)) {
    k <- d$index_after_first24h==1 & is.finite(d$apache_iv); k[is.na(k)] <- FALSE
    evaluate_scores(d[k,,drop=FALSE],data.frame(clinical_8=p$clinical_8[k],APACHE_IV=d$apache_iv[k]),
      db,"severity_score_rank_comparison",section="R5",probability_metrics=FALSE,paired=TRUE,
      note="First-day APACHE IV score, first qualifying rhythm documentation >=24h; actual result availability not verified.")
  }
}
# Limited revision-stage clinical characterization. Laboratory source-scale
# electrolyte summaries only, no cross-database cutoff or augmentation until unit/timestamp audit.
describe_num <- function(x,db,analysis,metric,group_y,note="") {
  ok <- is.finite(x); n <- length(x); y <- group_y
  report("R5",db,analysis,"all",paste0(metric,"_available_n"),sum(ok),n,sum(y),note=note)
  if(any(ok)) {
    q <- quantile(x[ok],c(0.25,0.5,0.75),names=FALSE)
    for(j in 1:3) report("R5",db,analysis,"all",paste0(metric,c("_q1","_median","_q3")[j]),
      q[j],sum(ok),sum(y[ok]),note=note)
  }
}
for(db in names(cohorts45)) {
  d <- cohorts45[[db]]; y <- d[[yvar]]
  for(g in c("all","composite_event","no_composite_event")) {
    j <- if(g=="all") rep(TRUE,nrow(d)) else if(g=="composite_event") y==1 else y==0
    for(v in intersect(c("hr_mean_pre6","hr_last_pre1","potassium_min_pre24","magnesium_min_pre24"),names(d))) {
      describe_num(d[[v]][j],db,paste0("clinical_description_",g),v,y[j],
        note=if(grepl("potassium|magnesium",v)) "Archived pre-index numeric values; cross-source unit/timestamp fidelity not independently established." else "Pre-index heart rate; not ventricular rate during rhythm episode.")
    }
    # Exact-record-time heart rate is the closest observable proxy; no RVR diagnosis.
    a <- j & is.finite(d$hr_near_index15)&d$hr_near_index15_offset_min==0
    a[is.na(a)] <- FALSE
    describe_num(d$hr_near_index15[a],db,paste0("clinical_description_",g),"HR_at_documentation",y[a],
                 note="Co-recorded HR, not ECG-adjudicated ventricular rate.")
    report("R5",db,paste0("clinical_description_",g),"all","HR_at_documentation_coverage",sum(a),sum(j),sum(y[a]))
    report("R5",db,paste0("clinical_description_",g),"all","HR_at_documentation_ge110_n",
           sum(d$hr_near_index15[a]>=110),sum(a),sum(y[a]),note="Descriptive elevated HR cut point (bpm); does not establish RVR.")
  }
  if(all(c("lactate_last_pre6","lactate_first_post6")%in%names(d))) {
    v <- d$lactate_first_post6-d$lactate_last_pre6
    describe_num(v,db,"paired_lactate_description","post_minus_pre_mmol_L",y,
                 note="Selected paired measurements, post-index sampling may be after escalation; no causal or prognostic model.")
    report("R5",db,"paired_lactate_description","all","positive_change_n",sum(v>0,na.rm=TRUE),sum(is.finite(v)),sum(y[is.finite(v)]),
           note="Recorded increase only; no validated deterioration threshold.")
  }
  if(all(c("possible_stemi_flag","possible_nstemi_flag")%in%names(d))) {
    s <- d$possible_stemi_flag; t <- d$possible_nstemi_flag
    code <- ifelse(is.na(s)|is.na(t),"unclassified",ifelse(s==1&t==0,"STEMI_code_only",
             ifelse(s==0&t==1,"NSTEMI_code_only",ifelse(s==1&t==1,"both_codes","unclassified"))))
    for(g in c("STEMI_code_only","NSTEMI_code_only","both_codes","unclassified")) {
      k <- code==g
      report("R5",db,"MI_diagnosis_code_description","all",g,sum(k),nrow(d),sum(y[k]),note="Hospital diagnostic coding, not confirmed index-time MI phenotype.")
    }
  }
}

# Net benefit across fixed analysis thresholds (not recommended treatment thresholds).
# Include score-only and hemodynamic reference instead of reporting the full model alone.
for(db in names(cohorts45)) {
  d <- cohorts45[[db]]; p <- preds45[[db]]; y <- d[[yvar]]; n <- nrow(d)
  for(pt in c(0.10,0.20,0.30,0.40,0.50)) {
    label <- paste0("threshold_",formatC(pt,format="f",digits=2))
    for(nm in names(p)) {
      high <- p[[nm]]>=pt
      nb <- sum(high & y==1)/n - (sum(high & y==0)/n)*pt/(1-pt)
      report("R5",db,paste0("DCA_",label),nm,"net_benefit",nb,n,sum(y),
             note=if(db=="MIMIC-IV") "Apparent decision-curve analysis; illustrative thresholds." else "Exploratory cross-database; illustrative thresholds.")
    }
    report("R5",db,paste0("DCA_",label),"all_positive","net_benefit",mean(y)-(1-mean(y))*pt/(1-pt),n,sum(y))
    report("R5",db,paste0("DCA_",label),"none_positive","net_benefit",0,n,sum(y))
  }
}
# Same-eICU intercept-only update: descriptive local update (not independent validation).
for(nm in c("clinical_8","hemodynamic_5","vaso_only_1")) {
  p <- pe[[nm]]; alpha <- unname(calibration(ye,p)["cal_intercept"])
  upd <- plogis(qlogis(pmin(pmax(p,1e-10),1-1e-10))+alpha)
  q <- metrics8(ye,upd)
  for(k in names(q)) report("R5","eICU","same_sample_intercept_update",nm,k,q[k],nrow(e_fix),sum(ye),
                            note="Updated and evaluated on same sample; descriptive only.")
}
# Clean refit coefficients + preprocessing for reproducibility, aggregate only.
for(v in names(fix_fit$beta$clinical_8)) report("R5","MIMIC-IV","clean_refit_parameters","clinical_8",
  paste0("beta_",v),fix_fit$beta$clinical_8[[v]],nrow(m_fix),sum(ym))
for(v in core8) {
  report("R5","MIMIC-IV","clean_refit_parameters","clinical_8",paste0("median_",v),fix_fit$prep$med[[v]],nrow(m_fix),sum(ym))
  if(v!="male") {
    report("R5","MIMIC-IV","clean_refit_parameters","clinical_8",paste0("mean_",v),fix_fit$prep$mu[[v]],nrow(m_fix),sum(ym))
    report("R5","MIMIC-IV","clean_refit_parameters","clinical_8",paste0("sd_",v),fix_fit$prep$sd[[v]],nrow(m_fix),sum(ym))
  }
}
r4_r5_summary <- write_r45()
cat("\n===== R4-R5 key results =====\n")
print(subset(r4_r5_summary,metric%in%c("auc","optimism_corrected_auc","brier","optimism_corrected_brier")&
  ((section=="R4"&model%in%c("clinical_8","no_vaso_7"))|section=="R5")),row.names=FALSE)
cat("\nAggregate saved: ",out_r45,"\nUpload R4_R5_revision_summary.csv only.\n",sep="")
} else {
  r4_r5_summary <- prior_r45
  cat("\nR4-R5 existing result retained. Set force_r45 <- TRUE only for intentional fresh run.\n")
}
# ---- R4_R5 END ----

# ---- R6 START ----
# Final targeted reviewer-requested clinical description: not a new model-selection round.
# Optional K/Mg fixed-predictor sensitivity; no post-index measurements in prediction.
out_r6 <- file.path(data_dir,"R6_revision_summary.csv")
q5_files <- file.path(data_dir,c("MIMIC_NOAF_Q5.csv","eICU_NOAF_Q5.csv"))
prior_r6 <- if(file.exists(out_r6)) tryCatch(read.csv(out_r6,check.names=FALSE),error=function(e) NULL) else NULL
prior6_ok <- !is.null(prior_r6) && all(c("cohort","analysis","metric","n","events","estimate","iterations")%in%names(prior_r6)) &&
 any(prior_r6$analysis=="electrolyte_sensitivity_internal" & prior_r6$metric=="valid_iterations" &
     prior_r6$estimate==300 & prior_r6$n==738 & prior_r6$events==243,na.rm=TRUE) &&
 any(prior_r6$analysis=="electrolyte_sensitivity_exploratory" & prior_r6$metric=="auc" &
     prior_r6$n==212 & prior_r6$events==39 & prior_r6$iterations==1000,na.rm=TRUE)
if(!force_r6 && prior6_ok) {
  r6 <- prior_r6
  cat("\nR6 existing result retained. No new resampling.\n")
} else if(!all(file.exists(q5_files))) {
  cat("\nR6 not run; missing local Q5 files: ",paste(basename(q5_files[!file.exists(q5_files)]),collapse=", "),"\n",sep="")
} else {
rr <- list()
add_q5 <- function(d,filename) {
  q <- read_export(filename)
  stopifnot("study_row_id" %in% names(q),!anyNA(q$study_row_id),
            !anyDuplicated(q$study_row_id),setequal(d$study_row_id,q$study_row_id))
  q <- q[match(d$study_row_id,q$study_row_id),,drop=FALSE]
  stopifnot(identical(as.character(d$study_row_id),as.character(q$study_row_id)))
  v <- setdiff(names(q),"study_row_id")
  if(length(intersect(v,names(d)))) stop("Duplicate Q5/Q4 variables: ",paste(intersect(v,names(d)),collapse=", "))
  cbind(d,q[,v,drop=FALSE])
}
m6 <- add_q5(m_fix,"MIMIC_NOAF_Q5.csv")
e6 <- add_q5(e_fix,"eICU_NOAF_Q5.csv")
m5cols <- setdiff(names(m6),names(m_fix))
e5cols <- setdiff(names(e6),names(e_fix))
if(file.exists(file.path(data_dir,"MIMIC_NOAF_Q5_ICD.csv"))) {
  old <- names(m6)
  m6 <- add_q5(m6,"MIMIC_NOAF_Q5_ICD.csv")
  m5cols <- c(m5cols,setdiff(names(m6),old))
}
describe6 <- function(d,db,cols) {
  for(g in c("all","composite_event","no_composite_event")) {
    x <- if(g=="all") d else d[d[[yvar]]==as.integer(g=="composite_event"),,drop=FALSE]
    n <- nrow(x); ev <- sum(x[[yvar]])
    for(v in grep("_n$",cols,value=TRUE)) {
      k <- sum(is.finite(x[[v]]) & x[[v]]>0)
      report("R6",db,paste0("recorded_",g),v,"patients_with_record",k,n,ev,
             note="No matching record does not establish absence; order, chart and billing sources differ.")
    }
    for(v in intersect(c("k_min_verified","mg_min_verified","trop_i_max_ng_ml","trop_t_max_ng_ml"),cols)) {
      z <- x[[v]][is.finite(x[[v]])]
      report("R6",db,paste0("verified_laboratory_",g),v,"observed_n",length(z),n,ev,
             note="Explicit units and conservative source availability; K mmol/L; Mg mg/dL; troponin ng/mL.")
      if(length(z)) report("R6",db,paste0("verified_laboratory_",g),v,"median",median(z),n,ev,
                            lower=unname(quantile(z,.25)),upper=unname(quantile(z,.75)),
                            note="Lower/upper are Q1/Q3, not confidence limits; observed records only.")
    }
  }
  # Among patients with treatment escalation and a post-index matching medication record.
  # For eICU orders, timestamps are order-start fields, not confirmed administration.
  for(v in grep("_first_post_h$",cols,value=TRUE)) {
    use <- d$outcome_treatment==1 & is.finite(d[[v]])
    k <- sum(use); known <- use & is.finite(d$first_treatment_record_h)
    report("R6",db,"postindex_medication_timing",v,"with_medication_and_escalation",k,nrow(d),sum(d$outcome_treatment))
    for(metric in c("before","same_record_time","after","unknown_escalation_time")) {
      z <- switch(metric,before=sum(known & d[[v]]<d$first_treatment_record_h,na.rm=TRUE),
                  same_record_time=sum(known & d[[v]]==d$first_treatment_record_h,na.rm=TRUE),
                  after=sum(known & d[[v]]>d$first_treatment_record_h,na.rm=TRUE),
                  unknown_escalation_time=sum(use & !known))
      report("R6",db,"postindex_medication_timing",v,metric,z,k,NA_integer_,
             note="Denominator: escalation plus post-index matching record; chronology of records, not causal sequence.")
    }
  }
}
describe6(m6,"MIMIC-IV",m5cols); describe6(e6,"eICU",e5cols)

# Fixed exploratory sensitivity with the same eight variables plus exactly two
# pre-index lab summaries. No variable screening, no eICU-driven selection.
# Coverage threshold is an operational rule against predominantly imputed predictors.
extra6 <- c("k_min_verified","mg_min_verified")
stopifnot(all(extra6%in%names(m6)),all(extra6%in%names(e6)))
coverage6 <- function(d) vapply(d[extra6],function(x) mean(is.finite(x)),numeric(1))
cm <- coverage6(m6); ce <- coverage6(e6)
for(db in c("MIMIC-IV","eICU")) {
  d <- if(db=="MIMIC-IV") m6 else e6
  co <- coverage6(d)
  for(v in extra6) report("R6",db,"electrolyte_sensitivity_coverage",v,"observed_fraction",co[[v]],nrow(d),sum(d[[yvar]]))
  report("R6",db,"electrolyte_sensitivity_coverage","both","eligible",as.integer(all(co>=0.50)),nrow(d),sum(d[[yvar]]),
         note="Operational >/=50% observed in each variable; no inferential adequacy claim.")
}
fit6 <- function(d) {
  pp <- learn8(d); z <- apply8(d,pp); u <- d[,extra6,drop=FALSE]
  med <- vapply(u,function(x) median(x[is.finite(x)]),numeric(1))
  if(any(!is.finite(med))) return(NULL)
  for(v in extra6) u[[v]][!is.finite(u[[v]])] <- med[[v]]
  mu <- vapply(u,mean,numeric(1)); sig <- vapply(u,sd,numeric(1))
  if(any(!is.finite(sig)|sig==0)) return(NULL)
  for(v in extra6) u[[v]] <- (u[[v]]-mu[[v]])/sig[[v]]
  X <- design8(z,core8); X10 <- cbind(X,as.matrix(u)); y <- d[[yvar]]
  b8 <- safe_fit(X,y); b10 <- safe_fit(X10,y)
  if(is.null(b8)||is.null(b10)) return(NULL)
  list(pp=pp,med=med,mu=mu,sd=sig,b8=b8,b10=b10)
}
pred6 <- function(f,d) {
  X <- design8(apply8(d,f$pp),core8); u <- d[,extra6,drop=FALSE]
  for(v in extra6) {
    u[[v]][!is.finite(u[[v]])] <- f$med[[v]]
    u[[v]] <- (u[[v]]-f$mu[[v]])/f$sd[[v]]
  }
  list(clinical_8=plogis(drop(X%*%f$b8)),clinical_8_plus_K_Mg=plogis(drop(cbind(X,as.matrix(u))%*%f$b10)))
}
measure6 <- function(y,pp) {
  ans <- t(vapply(pp,function(p) metrics8(y,p,FALSE)[c("auc","brier")],numeric(2)))
  rbind(ans,delta=ans[2,]-ans[1,])
}
if(all(cm>=.50)) {
  f6 <- fit6(m6)
  if(!is.null(f6)) {
    A <- measure6(m6[[yvar]],pred6(f6,m6))
    B6 <- 300L; set.seed(20261223)
    vals <- array(NA_real_,c(B6,3,2),dimnames=list(NULL,rownames(A),colnames(A)))
    for(b in seq_len(B6)) {
      i <- sample.int(nrow(m6),replace=TRUE); t <- m6[i,,drop=FALSE]
      f <- tryCatch(fit6(t),error=function(e) NULL)
      if(!is.null(f)) vals[b,,] <- measure6(t[[yvar]],pred6(f,t))-measure6(m6[[yvar]],pred6(f,m6))
    }
    good <- apply(is.finite(vals),1,all); nboot <- sum(good)
    report("R6","MIMIC-IV","electrolyte_sensitivity_internal","both","valid_iterations",nboot,nrow(m6),sum(m6[[yvar]]),iterations=B6)
    C <- if(nboot>=.90*B6) A-apply(vals[good,,,drop=FALSE],2:3,mean) else A*NA_real_
    for(i in rownames(A)) for(k in colnames(A)) {
      report("R6","MIMIC-IV","electrolyte_sensitivity_internal",i,paste0("apparent_",k),A[i,k],nrow(m6),sum(m6[[yvar]]))
      report("R6","MIMIC-IV","electrolyte_sensitivity_internal",i,paste0("optimism_corrected_",k),C[i,k],nrow(m6),sum(m6[[yvar]]),iterations=nboot,
             note="Fixed sensitivity; paired patient bootstrap repeating all preprocessing; delta is 10 minus 8.")
    }
    if(all(ce>=.50)) {
      pred <- pred6(f6,e6); A <- measure6(e6[[yvar]],pred)
      cluster <- "hospital_cluster"%in%names(e6) && !anyNA(e6$hospital_cluster) && length(unique(e6$hospital_cluster))>=10
      units <- if(cluster) split(seq_len(nrow(e6)),e6$hospital_cluster) else as.list(seq_len(nrow(e6)))
      B6 <- 1000L
      vals <- array(NA_real_,c(B6,3,2),dimnames=list(NULL,rownames(A),colnames(A)))
      for(b in seq_len(B6)) {
        i <- unlist(units[sample.int(length(units),replace=TRUE)],use.names=FALSE)
        if(length(unique(e6[[yvar]][i]))==2L) vals[b,,] <- measure6(e6[[yvar]][i],lapply(pred,`[`,i))
      }
      for(i in rownames(A)) for(k in colnames(A)) {
        z <- vals[,i,k]; z <- z[is.finite(z)]; valid <- length(z)
        ci <- if(valid>=.90*B6) quantile(z,c(.025,.975)) else c(NA_real_,NA_real_)
        report("R6","eICU","electrolyte_sensitivity_exploratory",i,k,A[i,k],nrow(e6),sum(e6[[yvar]]),
               lower=ci[1],upper=ci[2],iterations=valid,
               note=paste("Delta=10 minus 8; fixed MIMIC fits;",if(cluster) "hospital cluster bootstrap" else "patient bootstrap"))
      }
    }
  } else report("R6","MIMIC-IV","electrolyte_sensitivity_internal","both","fit_failed",1,nrow(m6),sum(m6[[yvar]]))
}
r6 <- do.call(rbind,rr)
for(v in c("estimate","lower","upper")) r6[[v]] <- round(r6[[v]],8)
write.csv(r6,out_r6,row.names=FALSE,na="",fileEncoding="UTF-8")
cat("\nR6 complete. Upload only: ",out_r6,"\n",sep="")
print(subset(r6,analysis=="electrolyte_sensitivity_coverage" | grepl("electrolyte_sensitivity_(internal|exploratory)",analysis)),row.names=FALSE)
}
# ---- R6 END ----

# ---- R7_PUBLICATION_EXPORT START ----
# Publication-only refresh after reviewer-requested chronology correction.
# No new predictor selection or bootstrap; existing R1-R6 results are retained.
# Export only aggregate summaries and plotting coordinates on a fixed threshold grid.
# No patient ID, hospital ID, row-level score, or source record is written.
stopifnot(file.exists(out_r13),file.exists(out_r45),file.exists(out_r6))
rr <- list()
vars7 <- c("age","male","hours_from_icu_to_noaf","hr_mean_pre6","map_min_pre6",
  "rr_mean_pre6","spo2_min_pre6","bicarbonate_min_pre24","creatinine_max_pre24",
  "bun_max_pre24","potassium_max_pre24","wbc_max_pre24","hemoglobin_min_pre24",
  "platelet_min_pre24","vaso_agent_count_pre6")
lo7 <- setNames(c(18,0,0,20,20,4,50,0,0,0,1,0,3,5,0),vars7)
hi7 <- setNames(c(100,1,Inf,250,200,80,100,60,20,300,10,200,25,1500,10),vars7)
clean7 <- function(d) {
  stopifnot(all(vars7 %in% names(d)))
  z <- d[,vars7,drop=FALSE]
  for(v in vars7) {
    x <- suppressWarnings(as.numeric(z[[v]]))
    if(any(!is.na(z[[v]]) & is.na(x))) stop("Nonnumeric publication variable: ",v)
    x[!is.finite(x)|x<lo7[[v]]|x>hi7[[v]]] <- NA_real_
    if(v=="male") x[!x %in% 0:1] <- NA_real_
    z[[v]] <- x
  }
  z
}
summ7 <- function(d,db) {
  z <- clean7(d)
  for(g in c("all","composite_event","no_composite_event")) {
    i <- if(g=="all") rep(TRUE,nrow(d)) else d[[yvar]]==as.integer(g=="composite_event")
    n <- sum(i); ev <- sum(d[[yvar]][i])
    for(v in vars7) {
      x <- z[[v]][i]; a <- x[is.finite(x)]
      report("R7",db,paste0("baseline_",g),v,"observed_n",length(a),n,ev)
      if(v=="male") {
        report("R7",db,paste0("baseline_",g),v,"male_n",sum(a==1),n,ev,
               note="Percent denominator=observed_n.")
      } else if(length(a)) {
        report("R7",db,paste0("baseline_",g),v,"median",median(a),n,ev,
              lower=unname(quantile(a,.25)),upper=unname(quantile(a,.75)),
              note="Lower/upper are IQR; non-imputed observations within original Step 3 ranges.")
      }
    }
  }
  invisible(NULL)
}
summ7(m_fix,"MIMIC-IV"); summ7(e_fix,"eICU")
# Main model coefficients and model-based Wald intervals, same fixed specification.
z7 <- apply8(m_fix,fix_fit$prep)
fit7 <- glm(y ~ .,data=data.frame(y=ym,z7[,core8,drop=FALSE]),family=binomial(),
            control=glm.control(maxit=50))
stopifnot(isTRUE(fit7$converged), max(abs(unname(coef(fit7))-unname(fix_fit$beta$clinical_8)))<1e-7)
cm7 <- summary(fit7)$coefficients
for(v in rownames(cm7)) {
  b <- cm7[v,1]; se <- cm7[v,2]
  report("R7","MIMIC-IV","coefficients",v,"beta",b,nrow(m_fix),sum(ym))
  report("R7","MIMIC-IV","coefficients",v,"se",se,nrow(m_fix),sum(ym))
  report("R7","MIMIC-IV","coefficients",v,"odds_ratio",exp(b),nrow(m_fix),sum(ym),
         lower=exp(b-qnorm(.975)*se),upper=exp(b+qnorm(.975)*se),
         note="Wald CI conditional on fixed eight-predictor specification.")
  report("R7","MIMIC-IV","coefficients",v,"p_value",cm7[v,4],nrow(m_fix),sum(ym))
}
# Grouped calibration and risk quintile table (original quantile-cut definition).
# Threshold/ROC curves use a fixed grid; no individual predicted probabilities exported.
metric_div7 <- function(a,b) if(b>0) a/b else NA_real_
get_thresh7 <- function(y,p,t) {
  high <- p>=t
  tp <- sum(high & y==1); fp <- sum(high & y==0)
  tn <- sum(!high & y==0); fn <- sum(!high & y==1)
  c(tp=tp,fp=fp,tn=tn,fn=fn,high_risk_n=sum(high),
    sensitivity=metric_div7(tp,tp+fn),specificity=metric_div7(tn,tn+fp),
    ppv=metric_div7(tp,tp+fp),npv=metric_div7(tn,tn+fn),
    accuracy=mean(high==y),f1=metric_div7(2*tp,2*tp+fp+fn))
}
for(db in c("MIMIC-IV","eICU")) {
  d <- if(db=="MIMIC-IV") m_fix else e_fix
  pr <- if(db=="MIMIC-IV") pm else pe
  y <- d[[yvar]]; n <- length(y); ev <- sum(y); p <- pr$clinical_8
  cut7 <- unique(quantile(p,seq(0,1,length.out=6),na.rm=TRUE,type=7))
  if(length(cut7)<6) warning("Tied quintile cutpoints in ",db)
  group7 <- cut(p,breaks=cut7,include.lowest=TRUE,labels=FALSE)
  stopifnot(!anyNA(group7),sum(tabulate(group7))==n)
  for(q in sort(unique(group7))) {
    i <- group7==q
    # mean predicted and observed group rates are all aggregate.
    for(k in c("observed_rate","mean_pred","min_pred","max_pred")) {
      a <- switch(k,observed_rate=mean(y[i]),mean_pred=mean(p[i]),min_pred=min(p[i]),max_pred=max(p[i]))
      report("R7",db,"risk_quintile",as.character(q),k,a,sum(i),sum(y[i]))
    }
  }
  pred7 <- list(clinical_8=p,hemodynamic_5=pr$hemodynamic_5,vaso_only_1=pr$vaso_only_1)
  if(db=="eICU") {
    lp <- qlogis(pmin(pmax(p,1e-10),1-1e-10))
    alpha <- unname(calibration(y,p)["cal_intercept"])
    pred7$clinical_8_intercept_updated <- plogis(lp+alpha)
  }
  # Clinical model ROC, sampled at fixed probability thresholds (including endpoints).
  for(t in seq(0,1,by=.005)) {
    a <- get_thresh7(y,p,t)
    report("R7",db,"roc_fixed_grid","clinical_8","tpr",a["sensitivity"],n,ev,comparator=sprintf("%.3f",t))
    report("R7",db,"roc_fixed_grid","clinical_8","fpr",1-a["specificity"],n,ev,comparator=sprintf("%.3f",t))
  }
  # Descriptive decision curve, with simple clinical alternatives.
  for(t in seq(.01,.60,by=.01)) {
    w <- t/(1-t)
    for(nm in names(pred7)) {
      a <- get_thresh7(y,pred7[[nm]],t)
      report("R7",db,"decision_curve",nm,"net_benefit",(a["tp"]-a["fp"]*w)/n,n,ev,comparator=sprintf("%.2f",t))
      if(round(t*100) %in% c(10,20,30,40,50,60)) {
        for(k in names(a)) report("R7",db,"thresholds",nm,k,a[k],n,ev,comparator=sprintf("%.2f",t))
      }
    }
    report("R7",db,"decision_curve","all_positive","net_benefit",mean(y)-(1-mean(y))*w,n,ev,comparator=sprintf("%.2f",t))
    report("R7",db,"decision_curve","none_positive","net_benefit",0,n,ev,comparator=sprintf("%.2f",t))
  }
  for(k in c("auc","brier","mean_pred","cal_intercept","cal_slope")) {
    a <- metrics8(y,p)[k]
    report("R7",db,"verification","clinical_8",k,a,n,ev)
  }
}
# Source summary check: exact row/event counts and fixed-model AUC/Brier agree.
stopifnot(abs(auc_rank(ym,pm$clinical_8)-0.769971)<1e-5,
          abs(auc_rank(ye,pe$clinical_8)-0.707722)<1e-5,
          abs(mean((ym-pm$clinical_8)^2)-0.179733)<1e-5,
          abs(mean((ye-pe$clinical_8)^2)-0.163891)<1e-5)
r7 <- do.call(rbind,rr)
# Coefficient P values keep full precision; all other fields retain 8 decimals.
for(v in c("estimate","lower","upper")) {
  i <- !(r7$metric=="p_value" & v=="estimate")
  r7[[v]][i] <- round(r7[[v]][i],8)
}
out_r7 <- file.path(data_dir,"R7_publication_summary.csv")
write.csv(r7,out_r7,row.names=FALSE,na="",fileEncoding="UTF-8")
cat("\n===== Publication export complete (no new resampling) =====\n")
print(subset(r7,analysis=="verification" | (analysis=="risk_quintile" & metric=="observed_rate")),row.names=FALSE)
cat("\nUpload only: ",out_r7,"\n",sep="")
# ---- R7_PUBLICATION_EXPORT END ----
