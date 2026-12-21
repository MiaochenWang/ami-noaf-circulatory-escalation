# EJMR final local verification — no new cohort, no new bootstrap or variable selection.
# Run source(file.choose(), encoding = "UTF-8") and select THIS script.
# Uses the original audited fixed-model functions copied verbatim from the revision master.
# Only two small output files of aggregate checks / R session metadata; never exports patient rows.
local({
data_dir <- Sys.getenv("AMI_NOAF_DATA_DIR", unset = "")
if (!nzchar(data_dir) || !all(file.exists(file.path(data_dir,c("MIMIC_NOAF_Q4.csv","eICU_NOAF_Q4.csv"))))) {
  message("Select your local MIMIC_NOAF_Q4.csv (eICU_NOAF_Q4.csv must be in the same folder).")
  f <- file.choose()
  if (basename(f) != "MIMIC_NOAF_Q4.csv") stop("Select MIMIC_NOAF_Q4.csv, not another file.")
  data_dir <- dirname(f)
}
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


# Fixed corrected 738-patient fit; parameters from aggregate results rounded to 8 decimals.
predict_noaf24 <- function(data) {
  required <- c("age","male","hr_mean_pre6","map_min_pre6","bicarbonate_min_pre24","wbc_max_pre24","platelet_min_pre24","vaso_agent_count_pre6")
  if (!all(required %in% names(data))) stop("Missing required columns")
  lp <- rep(-0.64260159, nrow(data))
  x <- suppressWarnings(as.numeric(data[["age"]]))
  x[!is.finite(x) | x < 18 | x > 100] <- NA_real_
  x[is.na(x)] <- 75.40444931
  x <- (x - 74.62454043) / 10.9779753
  lp <- lp + (0.167341) * x
  x <- suppressWarnings(as.numeric(data[["male"]]))
  x[!is.finite(x) | x < 0 | x > 1 | !x %in% c(0,1)] <- NA_real_
  x[is.na(x)] <- 1.0
  lp <- lp + (-0.29147455) * x
  x <- suppressWarnings(as.numeric(data[["hr_mean_pre6"]]))
  x[!is.finite(x) | x < 20 | x > 250] <- NA_real_
  x[is.na(x)] <- 87.83333333
  x <- (x - 89.44196811) / 17.04631712
  lp <- lp + (0.2969743) * x
  x <- suppressWarnings(as.numeric(data[["map_min_pre6"]]))
  x[!is.finite(x) | x < 20 | x > 200] <- NA_real_
  x[is.na(x)] <- 64.0
  x <- (x - 64.3699187) / 10.11293167
  lp <- lp + (-0.36469987) * x
  x <- suppressWarnings(as.numeric(data[["bicarbonate_min_pre24"]]))
  x[!is.finite(x) | x < 0 | x > 60] <- NA_real_
  x[is.na(x)] <- 22.0
  x <- (x - 21.60433604) / 5.00860401
  lp <- lp + (-0.28311372) * x
  x <- suppressWarnings(as.numeric(data[["wbc_max_pre24"]]))
  x[!is.finite(x) | x < 0 | x > 200] <- NA_real_
  x[is.na(x)] <- 13.1
  x <- log1p(x)
  x <- (x - 2.65757658) / 0.44196761
  lp <- lp + (0.24331058) * x
  x <- suppressWarnings(as.numeric(data[["platelet_min_pre24"]]))
  x[!is.finite(x) | x < 5 | x > 1500] <- NA_real_
  x[is.na(x)] <- 154.0
  x <- log1p(x)
  x <- (x - 4.99734695) / 0.56189649
  lp <- lp + (-0.2115061) * x
  x <- suppressWarnings(as.numeric(data[["vaso_agent_count_pre6"]]))
  x[!is.finite(x) | x < 0 | x > 10] <- NA_real_
  x[is.na(x)] <- 0.0
  x <- (x - 0.69918699) / 1.04005239
  lp <- lp + (0.55157874) * x
  plogis(lp)
}


# Refit the fixed candidate specification, as in R2; no resampling.
fix_fit <- fit_set(m_fix)
stopifnot(!is.null(fix_fit))
pm <- pred_set(fix_fit,m_fix); pe <- pred_set(fix_fit,e_fix)
reference <- c(pm$clinical_8,pe$clinical_8)
computed <- c(predict_noaf24(m_fix),predict_noaf24(e_fix))
stopifnot(length(reference)==950L,length(computed)==950L,
          all(is.finite(reference)),all(is.finite(computed)))
archive <- read.csv(text = "metric,estimate\nbeta_(Intercept),-0.64260159\nbeta_age,0.167341\nbeta_male,-0.29147455\nbeta_hr_mean_pre6,0.2969743\nbeta_map_min_pre6,-0.36469987\nbeta_bicarbonate_min_pre24,-0.28311372\nbeta_wbc_max_pre24,0.24331058\nbeta_platelet_min_pre24,-0.2115061\nbeta_vaso_agent_count_pre6,0.55157874\nmedian_age,75.40444931\nmean_age,74.62454043\nsd_age,10.9779753\nmedian_male,1.0\nmedian_hr_mean_pre6,87.83333333\nmean_hr_mean_pre6,89.44196811\nsd_hr_mean_pre6,17.04631712\nmedian_map_min_pre6,64.0\nmean_map_min_pre6,64.3699187\nsd_map_min_pre6,10.11293167\nmedian_bicarbonate_min_pre24,22.0\nmean_bicarbonate_min_pre24,21.60433604\nsd_bicarbonate_min_pre24,5.00860401\nmedian_wbc_max_pre24,13.1\nmean_wbc_max_pre24,2.65757658\nsd_wbc_max_pre24,0.44196761\nmedian_platelet_min_pre24,154.0\nmean_platelet_min_pre24,4.99734695\nsd_platelet_min_pre24,0.56189649\nmedian_vaso_agent_count_pre6,0.0\nmean_vaso_agent_count_pre6,0.69918699\nsd_vaso_agent_count_pre6,1.04005239", stringsAsFactors=FALSE)
p <- fix_fit$prep
calc <- c(setNames(fix_fit$beta$clinical_8,paste0("beta_",names(fix_fit$beta$clinical_8))),
          setNames(p$med,paste0("median_",names(p$med))),
          setNames(p$mu,paste0("mean_",names(p$mu))),
          setNames(p$sd,paste0("sd_",names(p$sd))))
stopifnot(nrow(archive)==31L, !anyDuplicated(archive$metric),
          setequal(names(calc),archive$metric))
pdiff <- max(abs(calc[archive$metric]-archive$estimate))
stats <- c(auc_rank(m_fix[[yvar]],pm$clinical_8),mean((m_fix[[yvar]]-pm$clinical_8)^2),
           auc_rank(e_fix[[yvar]],pe$clinical_8),mean((e_fix[[yvar]]-pe$clinical_8)^2))
archived <- c(0.76997132,0.17973275,0.70772195,0.16389147)
perf_diff <- max(abs(stats-archived))
check <- data.frame(
  metric=c("mimic_n","mimic_events","eicu_n","eicu_events","n_checked",
           "max_abs_prediction_diff","mean_abs_prediction_diff",
           "parameters_checked","max_abs_parameter_diff",
           "mimic_auc","mimic_brier","eicu_auc","eicu_brier","max_abs_archived_metric_diff",
           "verification_pass"),
  estimate=c(nrow(m_fix),sum(m_fix[[yvar]]),nrow(e_fix),sum(e_fix[[yvar]]),length(reference),
             max(abs(reference-computed)),mean(abs(reference-computed)),
             nrow(archive),pdiff,stats,perf_diff,
             as.integer(max(abs(reference-computed))<1e-6 && pdiff<1e-6 && perf_diff<1e-6)))
write.csv(check,file.path(data_dir,"EJMR_local_verification_summary.csv"),row.names=FALSE,fileEncoding="UTF-8")
capture.output(sessionInfo(),file=file.path(data_dir,"EJMR_local_verification_sessionInfo.txt"))
print(check,row.names=FALSE)
cat("\nVerification R version:",R.version.string,"\n")
cat("Aggregate outputs in:",normalizePath(data_dir,winslash="/"),"\n")
if(tail(check$estimate,1)!=1) stop("Verification did not pass. Send only the two aggregate output files.")
})
