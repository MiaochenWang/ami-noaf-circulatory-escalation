# ============================================================
# AMI-NOAF circulatory treatment escalation model
# Step 1: Read exported CSV files and perform initial checks
# ============================================================

# 1. 设置工作目录
data_dir <- Sys.getenv("AMI_NOAF_DATA_DIR", unset = "")
if (!nzchar(data_dir) || !dir.exists(data_dir)) stop("Set AMI_NOAF_DATA_DIR to your authorized local data directory.", call. = FALSE)
data_dir <- normalizePath(data_dir, winslash = "/", mustWork = TRUE)

# 检查文件夹是否存在
if (!dir.exists(data_dir)) {
  stop("文件夹不存在，请检查路径：", data_dir)
}

setwd(data_dir)

cat("当前工作目录：\n")
print(getwd())

cat("\n当前文件夹中的文件：\n")
print(list.files())


# 2. 定义文件名
file_mimic_core     <- "export_mimic_core_model.csv"
file_mimic_extended <- "export_mimic_extended_model.csv"
file_eicu_core      <- "export_eicu_core_model.csv"
file_eicu_extended  <- "export_eicu_extended_model.csv"


# 3. 检查四个文件是否存在
needed_files <- c(
  file_mimic_core,
  file_mimic_extended,
  file_eicu_core,
  file_eicu_extended
)

file_check <- data.frame(
  file = needed_files,
  exists = file.exists(needed_files)
)

cat("\n文件存在性检查：\n")
print(file_check)

if (any(!file_check$exists)) {
  stop("有文件不存在，请检查文件名是否与代码一致。")
}


# 4. 读取CSV
# 如果Navicat导出的是UTF-8-BOM，这个设置通常最稳
mimic_core <- read.csv(
  file_mimic_core,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8-BOM",
  check.names = FALSE
)

mimic_extended <- read.csv(
  file_mimic_extended,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8-BOM",
  check.names = FALSE
)

eicu_core <- read.csv(
  file_eicu_core,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8-BOM",
  check.names = FALSE
)

eicu_extended <- read.csv(
  file_eicu_extended,
  stringsAsFactors = FALSE,
  fileEncoding = "UTF-8-BOM",
  check.names = FALSE
)


# 5. 查看基本维度
cat("\n数据维度：\n")
dim_summary <- data.frame(
  dataset = c("mimic_core", "mimic_extended", "eicu_core", "eicu_extended"),
  n_rows = c(nrow(mimic_core), nrow(mimic_extended), nrow(eicu_core), nrow(eicu_extended)),
  n_cols = c(ncol(mimic_core), ncol(mimic_extended), ncol(eicu_core), ncol(eicu_extended))
)

print(dim_summary)


# 6. 查看结局事件数
check_outcome <- function(dat, dataset_name) {
  if (!"outcome_escalation_24h" %in% names(dat)) {
    stop(dataset_name, " 中没有 outcome_escalation_24h 字段")
  }
  
  out <- data.frame(
    dataset = dataset_name,
    n = nrow(dat),
    event_n = sum(dat$outcome_escalation_24h == 1, na.rm = TRUE),
    non_event_n = sum(dat$outcome_escalation_24h == 0, na.rm = TRUE),
    missing_outcome_n = sum(is.na(dat$outcome_escalation_24h))
  )
  
  out$event_pct <- round(100 * out$event_n / out$n, 2)
  return(out)
}

outcome_summary <- rbind(
  check_outcome(mimic_core, "mimic_core"),
  check_outcome(mimic_extended, "mimic_extended"),
  check_outcome(eicu_core, "eicu_core"),
  check_outcome(eicu_extended, "eicu_extended")
)

cat("\n结局事件数检查：\n")
print(outcome_summary)


# 7. 检查Core字段是否完全一致
cat("\nCore字段一致性检查：\n")

core_same_names <- identical(names(mimic_core), names(eicu_core))
cat("MIMIC core 与 eICU core 字段是否完全一致：", core_same_names, "\n")

if (!core_same_names) {
  cat("\nMIMIC core 有但 eICU core 没有的字段：\n")
  print(setdiff(names(mimic_core), names(eicu_core)))
  
  cat("\neICU core 有但 MIMIC core 没有的字段：\n")
  print(setdiff(names(eicu_core), names(mimic_core)))
}


# 8. 检查Extended字段是否完全一致
cat("\nExtended字段一致性检查：\n")

extended_same_names <- identical(names(mimic_extended), names(eicu_extended))
cat("MIMIC extended 与 eICU extended 字段是否完全一致：", extended_same_names, "\n")

if (!extended_same_names) {
  cat("\nMIMIC extended 有但 eICU extended 没有的字段：\n")
  print(setdiff(names(mimic_extended), names(eicu_extended)))
  
  cat("\neICU extended 有但 MIMIC extended 没有的字段：\n")
  print(setdiff(names(eicu_extended), names(mimic_extended)))
}


# 9. 查看每个数据集前几行
cat("\nMIMIC core 前6行：\n")
print(head(mimic_core))

cat("\neICU core 前6行：\n")
print(head(eicu_core))


# 10. 保存R工作环境，方便后续继续
save.image(file = "AMI_NOAF_step1_read_and_check.RData")

cat("\nStep 1完成：已读取四个CSV，并保存工作环境为 AMI_NOAF_step1_read_and_check.RData\n")

# ============================================================
# Step 2: Merge datasets, clean variable types, check missingness and outliers
# ============================================================

# 1. 合并 core 和 extended 数据集
core_all <- rbind(mimic_core, eicu_core)
extended_all <- rbind(mimic_extended, eicu_extended)

cat("Core合并后维度：\n")
print(dim(core_all))

cat("\nExtended合并后维度：\n")
print(dim(extended_all))


# 2. 定义变量类型
id_vars <- c(
  "cohort_source",
  "cohort_role",
  "record_id",
  "patient_id",
  "hospital_stay_id",
  "hospital_id",
  "ward_id"
)

binary_vars <- c(
  "outcome_escalation_24h",
  "male",
  "hypotension_map65_pre6",
  "hypotension_sbp90_pre6",
  "hypoxemia_spo2_90_pre6",
  "vaso_pre6_any",
  "lactate_missing"
)

# 安全转数值函数
to_numeric_safe <- function(x) {
  suppressWarnings(as.numeric(x))
}

clean_dataset_types <- function(dat) {
  
  # ID类变量保持字符型
  for (v in intersect(id_vars, names(dat))) {
    dat[[v]] <- as.character(dat[[v]])
  }
  
  # 其他变量先转数值
  numeric_candidate_vars <- setdiff(names(dat), id_vars)
  for (v in numeric_candidate_vars) {
    dat[[v]] <- to_numeric_safe(dat[[v]])
  }
  
  # 二分类变量转为整数
  for (v in intersect(binary_vars, names(dat))) {
    dat[[v]] <- as.integer(dat[[v]])
  }
  
  return(dat)
}

core_all <- clean_dataset_types(core_all)
extended_all <- clean_dataset_types(extended_all)


# 3. 检查合并后结局事件数
cohort_outcome_summary <- function(dat) {
  out <- do.call(
    rbind,
    lapply(c("MIMIC-IV", "eICU"), function(coh) {
      sub <- dat[dat$cohort_source == coh, ]
      data.frame(
        cohort_source = coh,
        n = nrow(sub),
        event_n = sum(sub$outcome_escalation_24h == 1, na.rm = TRUE),
        non_event_n = sum(sub$outcome_escalation_24h == 0, na.rm = TRUE),
        missing_outcome_n = sum(is.na(sub$outcome_escalation_24h))
      )
    })
  )
  
  out$event_pct <- round(100 * out$event_n / out$n, 2)
  return(out)
}

core_outcome_check <- cohort_outcome_summary(core_all)
extended_outcome_check <- cohort_outcome_summary(extended_all)

cat("\nCore合并后结局检查：\n")
print(core_outcome_check)

cat("\nExtended合并后结局检查：\n")
print(extended_outcome_check)


# 4. 检查变量类型
type_summary_core <- data.frame(
  variable = names(core_all),
  class = sapply(core_all, function(x) paste(class(x), collapse = "/")),
  stringsAsFactors = FALSE
)

cat("\nCore变量类型：\n")
print(type_summary_core)


# 5. Core数据集缺失率检查
core_predictor_vars <- setdiff(
  names(core_all),
  c(
    "cohort_source",
    "cohort_role",
    "record_id",
    "patient_id",
    "hospital_stay_id",
    "hospital_id",
    "ward_id",
    "outcome_escalation_24h"
  )
)

missing_summary_by_cohort <- function(dat, vars) {
  res <- do.call(
    rbind,
    lapply(vars, function(v) {
      do.call(
        rbind,
        lapply(c("MIMIC-IV", "eICU"), function(coh) {
          x <- dat[dat$cohort_source == coh, v]
          data.frame(
            cohort_source = coh,
            variable = v,
            n = length(x),
            missing_n = sum(is.na(x)),
            missing_pct = round(100 * mean(is.na(x)), 2)
          )
        })
      )
    })
  )
  rownames(res) <- NULL
  return(res)
}

core_missing_summary <- missing_summary_by_cohort(core_all, core_predictor_vars)

cat("\nCore缺失率汇总：\n")
print(core_missing_summary)


# 6. Extended数据集额外变量缺失率检查
extended_extra_vars <- c("lactate_max_pre24", "lactate_missing", "ph_min_pre24")
extended_missing_extra <- missing_summary_by_cohort(
  extended_all,
  intersect(extended_extra_vars, names(extended_all))
)

cat("\nExtended额外变量缺失率：\n")
print(extended_missing_extra)


# 7. 连续变量分布和极端值初查
continuous_core_vars <- c(
  "age",
  "hours_from_icu_to_noaf",
  "hr_mean_pre6",
  "hr_max_pre6",
  "map_mean_pre6",
  "map_min_pre6",
  "sbp_mean_pre6",
  "sbp_min_pre6",
  "rr_mean_pre6",
  "spo2_min_pre6",
  "shock_index_mean_pre6",
  "shock_index_worst_pre6",
  "bicarbonate_min_pre24",
  "creatinine_max_pre24",
  "bun_max_pre24",
  "potassium_max_pre24",
  "magnesium_min_pre24",
  "wbc_max_pre24",
  "hemoglobin_min_pre24",
  "platelet_min_pre24",
  "vaso_agent_count_pre6"
)

safe_quantile <- function(x, p) {
  if (all(is.na(x))) {
    return(NA_real_)
  } else {
    return(as.numeric(quantile(x, probs = p, na.rm = TRUE, type = 7)))
  }
}

distribution_summary_by_cohort <- function(dat, vars) {
  res <- do.call(
    rbind,
    lapply(vars, function(v) {
      do.call(
        rbind,
        lapply(c("MIMIC-IV", "eICU"), function(coh) {
          x <- dat[dat$cohort_source == coh, v]
          data.frame(
            cohort_source = coh,
            variable = v,
            non_missing_n = sum(!is.na(x)),
            missing_pct = round(100 * mean(is.na(x)), 2),
            mean = round(mean(x, na.rm = TRUE), 2),
            sd = round(sd(x, na.rm = TRUE), 2),
            min = round(safe_quantile(x, 0), 2),
            p1 = round(safe_quantile(x, 0.01), 2),
            q1 = round(safe_quantile(x, 0.25), 2),
            median = round(safe_quantile(x, 0.50), 2),
            q3 = round(safe_quantile(x, 0.75), 2),
            p99 = round(safe_quantile(x, 0.99), 2),
            max = round(safe_quantile(x, 1), 2)
          )
        })
      )
    })
  )
  rownames(res) <- NULL
  return(res)
}

core_distribution_summary <- distribution_summary_by_cohort(
  core_all,
  intersect(continuous_core_vars, names(core_all))
)

cat("\nCore连续变量分布汇总：\n")
print(core_distribution_summary)


# 8. 生理范围外极端值检查
range_table <- data.frame(
  variable = c(
    "age",
    "hours_from_icu_to_noaf",
    "hr_mean_pre6",
    "hr_max_pre6",
    "map_mean_pre6",
    "map_min_pre6",
    "sbp_mean_pre6",
    "sbp_min_pre6",
    "rr_mean_pre6",
    "spo2_min_pre6",
    "shock_index_mean_pre6",
    "shock_index_worst_pre6",
    "bicarbonate_min_pre24",
    "creatinine_max_pre24",
    "bun_max_pre24",
    "potassium_max_pre24",
    "magnesium_min_pre24",
    "wbc_max_pre24",
    "hemoglobin_min_pre24",
    "platelet_min_pre24",
    "vaso_agent_count_pre6"
  ),
  lower = c(
    18, 0, 20, 20, 20, 20, 40, 40, 4, 50, 0.1, 0.1,
    0, 0, 0, 1, 0.2, 0, 3, 5, 0
  ),
  upper = c(
    100, Inf, 250, 250, 200, 200, 300, 300, 80, 100, 5, 8,
    60, 20, 300, 10, 8, 200, 25, 1500, 10
  ),
  stringsAsFactors = FALSE
)

count_out_of_range <- function(dat, cohort, variable, lower, upper) {
  x <- dat[dat$cohort_source == cohort, variable]
  if (is.infinite(upper)) {
    sum(!is.na(x) & x < lower)
  } else {
    sum(!is.na(x) & (x < lower | x > upper))
  }
}

range_check <- do.call(
  rbind,
  lapply(seq_len(nrow(range_table)), function(i) {
    v <- range_table$variable[i]
    lower <- range_table$lower[i]
    upper <- range_table$upper[i]
    
    data.frame(
      variable = v,
      lower = lower,
      upper = upper,
      mimic_out_of_range_n = count_out_of_range(core_all, "MIMIC-IV", v, lower, upper),
      eicu_out_of_range_n = count_out_of_range(core_all, "eICU", v, lower, upper)
    )
  })
)

range_check_nonzero <- range_check[
  range_check$mimic_out_of_range_n > 0 | range_check$eicu_out_of_range_n > 0,
]

cat("\n生理范围外变量检查，只有异常变量会显示：\n")
print(range_check_nonzero)


# 9. 保存Step 2结果
save(
  mimic_core,
  mimic_extended,
  eicu_core,
  eicu_extended,
  core_all,
  extended_all,
  core_outcome_check,
  extended_outcome_check,
  type_summary_core,
  core_missing_summary,
  extended_missing_extra,
  core_distribution_summary,
  range_check,
  range_check_nonzero,
  file = "AMI_NOAF_step2_merged_qc.RData"
)

cat("\nStep 2完成：已保存为 AMI_NOAF_step2_merged_qc.RData\n")

# ============================================================
# Step 3: Clean physiologically implausible values and define first core model variables
# ============================================================

# 如果当前环境中没有 core_all，则读取 Step 2 保存的环境
if (!exists("core_all") || !exists("extended_all")) {
  load("AMI_NOAF_step2_merged_qc.RData")
}

# 1. 定义生理范围
range_table_step3 <- data.frame(
  variable = c(
    "age",
    "hours_from_icu_to_noaf",
    "hr_mean_pre6",
    "hr_max_pre6",
    "map_mean_pre6",
    "map_min_pre6",
    "sbp_mean_pre6",
    "sbp_min_pre6",
    "rr_mean_pre6",
    "spo2_min_pre6",
    "shock_index_mean_pre6",
    "shock_index_worst_pre6",
    "bicarbonate_min_pre24",
    "creatinine_max_pre24",
    "bun_max_pre24",
    "potassium_max_pre24",
    "magnesium_min_pre24",
    "wbc_max_pre24",
    "hemoglobin_min_pre24",
    "platelet_min_pre24",
    "vaso_agent_count_pre6",
    "lactate_max_pre24",
    "ph_min_pre24"
  ),
  lower = c(
    18, 0,
    20, 20,
    20, 20,
    40, 40,
    4, 50,
    0.1, 0.1,
    0, 0, 0,
    1, 0.2,
    0, 3, 5,
    0,
    0, 6.5
  ),
  upper = c(
    100, Inf,
    250, 250,
    200, 200,
    300, 300,
    80, 100,
    5, 8,
    60, 20, 300,
    10, 8,
    200, 25, 1500,
    10,
    30, 8.0
  ),
  stringsAsFactors = FALSE
)

# 2. 清洗函数：超出生理范围的值置为 NA
clean_out_of_range_values <- function(dat, range_table) {
  
  dat_clean <- dat
  clean_log <- data.frame()
  
  for (i in seq_len(nrow(range_table))) {
    v <- range_table$variable[i]
    lower <- range_table$lower[i]
    upper <- range_table$upper[i]
    
    if (!v %in% names(dat_clean)) {
      next
    }
    
    x <- dat_clean[[v]]
    
    if (is.infinite(upper)) {
      bad <- !is.na(x) & x < lower
    } else {
      bad <- !is.na(x) & (x < lower | x > upper)
    }
    
    bad_n_total <- sum(bad)
    bad_n_mimic <- sum(bad & dat_clean$cohort_source == "MIMIC-IV")
    bad_n_eicu  <- sum(bad & dat_clean$cohort_source == "eICU")
    
    if (bad_n_total > 0) {
      dat_clean[[v]][bad] <- NA
      
      clean_log <- rbind(
        clean_log,
        data.frame(
          variable = v,
          lower = lower,
          upper = upper,
          bad_n_total = bad_n_total,
          bad_n_mimic = bad_n_mimic,
          bad_n_eicu = bad_n_eicu
        )
      )
    }
  }
  
  return(list(data = dat_clean, log = clean_log))
}

core_clean_obj <- clean_out_of_range_values(core_all, range_table_step3)
core_clean <- core_clean_obj$data
core_clean_log <- core_clean_obj$log

extended_clean_obj <- clean_out_of_range_values(extended_all, range_table_step3)
extended_clean <- extended_clean_obj$data
extended_clean_log <- extended_clean_obj$log


# 3. 确定第一版 Core model 候选变量
# 原则：
# - 不纳入 lactate 和 pH，因为 eICU 缺失过高
# - 暂不纳入 magnesium，因为 eICU缺失约27%
# - 暂不同时纳入过多高度相关的血压/休克指数变量
# - 第一版使用临床上最稳定、两库最可比的变量

core_model_vars_v1 <- c(
  "age",
  "male",
  "hours_from_icu_to_noaf",
  
  "hr_mean_pre6",
  "map_min_pre6",
  "rr_mean_pre6",
  "spo2_min_pre6",
  
  "bicarbonate_min_pre24",
  "creatinine_max_pre24",
  "bun_max_pre24",
  "potassium_max_pre24",
  "wbc_max_pre24",
  "hemoglobin_min_pre24",
  "platelet_min_pre24",
  
  "vaso_agent_count_pre6"
)

# 检查变量是否都存在
missing_model_vars <- setdiff(core_model_vars_v1, names(core_clean))

if (length(missing_model_vars) > 0) {
  stop("以下建模变量不存在：", paste(missing_model_vars, collapse = ", "))
}


# 4. 生成第一版建模数据
model_core_v1 <- core_clean[
  ,
  c(
    "cohort_source",
    "cohort_role",
    "record_id",
    "patient_id",
    "hospital_stay_id",
    "hospital_id",
    "ward_id",
    "outcome_escalation_24h",
    core_model_vars_v1
  )
]

# 5. 检查第一版建模变量缺失率
missing_selected_by_cohort <- function(dat, vars) {
  res <- do.call(
    rbind,
    lapply(vars, function(v) {
      do.call(
        rbind,
        lapply(c("MIMIC-IV", "eICU"), function(coh) {
          x <- dat[dat$cohort_source == coh, v]
          data.frame(
            cohort_source = coh,
            variable = v,
            n = length(x),
            missing_n = sum(is.na(x)),
            missing_pct = round(100 * mean(is.na(x)), 2)
          )
        })
      )
    })
  )
  rownames(res) <- NULL
  return(res)
}

model_core_v1_missing <- missing_selected_by_cohort(
  model_core_v1,
  core_model_vars_v1
)


# 6. 检查事件数/变量数比例
epv_summary <- do.call(
  rbind,
  lapply(c("MIMIC-IV", "eICU"), function(coh) {
    sub <- model_core_v1[model_core_v1$cohort_source == coh, ]
    data.frame(
      cohort_source = coh,
      n = nrow(sub),
      event_n = sum(sub$outcome_escalation_24h == 1, na.rm = TRUE),
      predictor_n = length(core_model_vars_v1),
      events_per_predictor = round(
        sum(sub$outcome_escalation_24h == 1, na.rm = TRUE) / length(core_model_vars_v1),
        2
      )
    )
  })
)


# 7. 检查连续变量相关性
continuous_model_vars_v1 <- setdiff(
  core_model_vars_v1,
  c("male")
)

get_high_cor_pairs <- function(dat, vars, cohort = "MIMIC-IV", threshold = 0.70) {
  
  sub <- dat[dat$cohort_source == cohort, vars, drop = FALSE]
  
  # 只保留至少有一定非缺失数量的变量
  keep_vars <- vars[sapply(sub, function(x) sum(!is.na(x)) >= 20)]
  sub <- sub[, keep_vars, drop = FALSE]
  
  cor_mat <- suppressWarnings(cor(sub, use = "pairwise.complete.obs"))
  
  if (length(cor_mat) == 0) {
    return(data.frame())
  }
  
  upper_idx <- which(upper.tri(cor_mat), arr.ind = TRUE)
  
  out <- data.frame(
    var1 = rownames(cor_mat)[upper_idx[, 1]],
    var2 = colnames(cor_mat)[upper_idx[, 2]],
    cor = cor_mat[upper_idx],
    abs_cor = abs(cor_mat[upper_idx])
  )
  
  out <- out[!is.na(out$abs_cor) & out$abs_cor >= threshold, ]
  out <- out[order(-out$abs_cor), ]
  rownames(out) <- NULL
  
  return(out)
}

high_cor_mimic_v1 <- get_high_cor_pairs(
  model_core_v1,
  continuous_model_vars_v1,
  cohort = "MIMIC-IV",
  threshold = 0.70
)

high_cor_eicu_v1 <- get_high_cor_pairs(
  model_core_v1,
  continuous_model_vars_v1,
  cohort = "eICU",
  threshold = 0.70
)


# 8. 查看结局分布
model_core_v1_outcome <- do.call(
  rbind,
  lapply(c("MIMIC-IV", "eICU"), function(coh) {
    sub <- model_core_v1[model_core_v1$cohort_source == coh, ]
    data.frame(
      cohort_source = coh,
      n = nrow(sub),
      event_n = sum(sub$outcome_escalation_24h == 1, na.rm = TRUE),
      non_event_n = sum(sub$outcome_escalation_24h == 0, na.rm = TRUE),
      event_pct = round(100 * mean(sub$outcome_escalation_24h == 1, na.rm = TRUE), 2)
    )
  })
)


# 9. 保存 Step 3 结果
save(
  core_clean,
  extended_clean,
  core_clean_log,
  extended_clean_log,
  model_core_v1,
  core_model_vars_v1,
  model_core_v1_missing,
  epv_summary,
  high_cor_mimic_v1,
  high_cor_eicu_v1,
  model_core_v1_outcome,
  file = "AMI_NOAF_step3_clean_define_vars.RData"
)

cat("\nStep 3完成：已保存为 AMI_NOAF_step3_clean_define_vars.RData\n")

# ============================================================
# Step 4: Imputation, transformation, and standardization
# ============================================================

# 如果当前环境中没有 Step 3 结果，则读取
if (!exists("model_core_v1") || !exists("core_model_vars_v1")) {
  load("AMI_NOAF_step3_clean_define_vars.RData")
}

# 1. 明确训练集和外部验证集
train_mimic_raw <- model_core_v1[model_core_v1$cohort_source == "MIMIC-IV", ]
test_eicu_raw   <- model_core_v1[model_core_v1$cohort_source == "eICU", ]

cat("训练集 MIMIC-IV 行数：", nrow(train_mimic_raw), "\n")
cat("验证集 eICU 行数：", nrow(test_eicu_raw), "\n")


# 2. 用 MIMIC-IV 计算每个变量的中位数，用于缺失值填补
impute_values_v1 <- sapply(core_model_vars_v1, function(v) {
  median(train_mimic_raw[[v]], na.rm = TRUE)
})

cat("\nMIMIC-IV训练集计算得到的填补值：\n")
print(impute_values_v1)


# 3. 缺失值填补函数
impute_by_training_median <- function(dat, vars, impute_values) {
  dat_imp <- dat
  
  for (v in vars) {
    missing_idx <- is.na(dat_imp[[v]])
    dat_imp[[v]][missing_idx] <- impute_values[[v]]
  }
  
  return(dat_imp)
}

train_mimic_imp <- impute_by_training_median(
  train_mimic_raw,
  core_model_vars_v1,
  impute_values_v1
)

test_eicu_imp <- impute_by_training_median(
  test_eicu_raw,
  core_model_vars_v1,
  impute_values_v1
)

model_core_v1_imp <- rbind(train_mimic_imp, test_eicu_imp)


# 4. 检查填补后是否还有缺失
check_missing_after_impute <- function(dat, vars, dataset_name) {
  data.frame(
    dataset = dataset_name,
    variable = vars,
    missing_n = sapply(vars, function(v) sum(is.na(dat[[v]]))),
    stringsAsFactors = FALSE
  )
}

missing_after_impute <- rbind(
  check_missing_after_impute(train_mimic_imp, core_model_vars_v1, "MIMIC-IV"),
  check_missing_after_impute(test_eicu_imp, core_model_vars_v1, "eICU")
)

cat("\n填补后缺失检查：\n")
print(missing_after_impute)


# 5. 构建转换变量
# 说明：
# - hours_from_icu_to_noaf, creatinine, BUN, WBC, platelet 右偏，使用 log1p 转换
# - 其他变量保留原始数值
# - male 保持二分类，不标准化

create_transformed_features <- function(dat) {
  out <- dat
  
  out$log1p_hours_from_icu_to_noaf <- log1p(out$hours_from_icu_to_noaf)
  out$log1p_creatinine_max_pre24  <- log1p(out$creatinine_max_pre24)
  out$log1p_bun_max_pre24         <- log1p(out$bun_max_pre24)
  out$log1p_wbc_max_pre24         <- log1p(out$wbc_max_pre24)
  out$log1p_platelet_min_pre24    <- log1p(out$platelet_min_pre24)
  
  return(out)
}

train_mimic_tf <- create_transformed_features(train_mimic_imp)
test_eicu_tf   <- create_transformed_features(test_eicu_imp)


# 6. 确定最终第一版建模变量
# 注意：这里使用转换后的变量替代部分原始变量
model_features_final_v1 <- c(
  "age",
  "male",
  "log1p_hours_from_icu_to_noaf",
  
  "hr_mean_pre6",
  "map_min_pre6",
  "rr_mean_pre6",
  "spo2_min_pre6",
  
  "bicarbonate_min_pre24",
  "log1p_creatinine_max_pre24",
  "log1p_bun_max_pre24",
  "potassium_max_pre24",
  "log1p_wbc_max_pre24",
  "hemoglobin_min_pre24",
  "log1p_platelet_min_pre24",
  
  "vaso_agent_count_pre6"
)

continuous_final_v1 <- setdiff(model_features_final_v1, "male")


# 7. 用 MIMIC-IV 训练集计算标准化参数
scaling_params_v1 <- data.frame(
  variable = continuous_final_v1,
  mean = sapply(continuous_final_v1, function(v) mean(train_mimic_tf[[v]], na.rm = TRUE)),
  sd = sapply(continuous_final_v1, function(v) sd(train_mimic_tf[[v]], na.rm = TRUE)),
  stringsAsFactors = FALSE
)

# 避免极端情况下 sd = 0
scaling_params_v1$sd[scaling_params_v1$sd == 0 | is.na(scaling_params_v1$sd)] <- 1

cat("\nMIMIC-IV训练集标准化参数：\n")
print(scaling_params_v1)


# 8. 标准化函数：只使用 MIMIC-IV 参数
standardize_by_training <- function(dat, scaling_params) {
  dat_std <- dat
  
  for (i in seq_len(nrow(scaling_params))) {
    v <- scaling_params$variable[i]
    m <- scaling_params$mean[i]
    s <- scaling_params$sd[i]
    
    new_v <- paste0(v, "_z")
    dat_std[[new_v]] <- (dat_std[[v]] - m) / s
  }
  
  return(dat_std)
}

train_mimic_processed <- standardize_by_training(train_mimic_tf, scaling_params_v1)
test_eicu_processed   <- standardize_by_training(test_eicu_tf, scaling_params_v1)

model_core_v1_processed <- rbind(train_mimic_processed, test_eicu_processed)


# 9. 最终进入模型的变量名
model_features_final_v1_z <- c(
  paste0(continuous_final_v1, "_z"),
  "male"
)

# 调整顺序，把 male 放在第二个位置附近
model_features_final_v1_z <- c(
  "age_z",
  "male",
  "log1p_hours_from_icu_to_noaf_z",
  "hr_mean_pre6_z",
  "map_min_pre6_z",
  "rr_mean_pre6_z",
  "spo2_min_pre6_z",
  "bicarbonate_min_pre24_z",
  "log1p_creatinine_max_pre24_z",
  "log1p_bun_max_pre24_z",
  "potassium_max_pre24_z",
  "log1p_wbc_max_pre24_z",
  "hemoglobin_min_pre24_z",
  "log1p_platelet_min_pre24_z",
  "vaso_agent_count_pre6_z"
)


# 10. 生成最终建模数据
model_ready_v1 <- model_core_v1_processed[
  ,
  c(
    "cohort_source",
    "cohort_role",
    "record_id",
    "patient_id",
    "hospital_stay_id",
    "hospital_id",
    "ward_id",
    "outcome_escalation_24h",
    model_features_final_v1_z
  )
]

# 11. 检查最终建模数据是否有缺失
final_missing_check <- data.frame(
  variable = model_features_final_v1_z,
  missing_mimic_n = sapply(model_features_final_v1_z, function(v) {
    sum(is.na(model_ready_v1[model_ready_v1$cohort_source == "MIMIC-IV", v]))
  }),
  missing_eicu_n = sapply(model_features_final_v1_z, function(v) {
    sum(is.na(model_ready_v1[model_ready_v1$cohort_source == "eICU", v]))
  }),
  stringsAsFactors = FALSE
)

# 12. 检查标准化后的 MIMIC-IV 均值和SD
z_distribution_check <- data.frame(
  variable = model_features_final_v1_z,
  mimic_mean = sapply(model_features_final_v1_z, function(v) {
    mean(model_ready_v1[model_ready_v1$cohort_source == "MIMIC-IV", v], na.rm = TRUE)
  }),
  mimic_sd = sapply(model_features_final_v1_z, function(v) {
    sd(model_ready_v1[model_ready_v1$cohort_source == "MIMIC-IV", v], na.rm = TRUE)
  }),
  eicu_mean = sapply(model_features_final_v1_z, function(v) {
    mean(model_ready_v1[model_ready_v1$cohort_source == "eICU", v], na.rm = TRUE)
  }),
  eicu_sd = sapply(model_features_final_v1_z, function(v) {
    sd(model_ready_v1[model_ready_v1$cohort_source == "eICU", v], na.rm = TRUE)
  }),
  stringsAsFactors = FALSE
)

z_distribution_check$mimic_mean <- round(z_distribution_check$mimic_mean, 3)
z_distribution_check$mimic_sd   <- round(z_distribution_check$mimic_sd, 3)
z_distribution_check$eicu_mean  <- round(z_distribution_check$eicu_mean, 3)
z_distribution_check$eicu_sd    <- round(z_distribution_check$eicu_sd, 3)


# 13. 最终结局检查
model_ready_outcome_check <- do.call(
  rbind,
  lapply(c("MIMIC-IV", "eICU"), function(coh) {
    sub <- model_ready_v1[model_ready_v1$cohort_source == coh, ]
    data.frame(
      cohort_source = coh,
      n = nrow(sub),
      event_n = sum(sub$outcome_escalation_24h == 1),
      non_event_n = sum(sub$outcome_escalation_24h == 0),
      event_pct = round(100 * mean(sub$outcome_escalation_24h == 1), 2)
    )
  })
)

# 14. 保存 Step 4 结果
save(
  train_mimic_raw,
  test_eicu_raw,
  train_mimic_imp,
  test_eicu_imp,
  model_core_v1_imp,
  train_mimic_tf,
  test_eicu_tf,
  train_mimic_processed,
  test_eicu_processed,
  model_core_v1_processed,
  model_ready_v1,
  model_features_final_v1,
  model_features_final_v1_z,
  impute_values_v1,
  scaling_params_v1,
  missing_after_impute,
  final_missing_check,
  z_distribution_check,
  model_ready_outcome_check,
  file = "AMI_NOAF_step4_impute_transform_standardize.RData"
)

cat("\nStep 4完成：已保存为 AMI_NOAF_step4_impute_transform_standardize.RData\n")

# ============================================================
# Step 5: Fit first core logistic model in MIMIC-IV and test in eICU
# ============================================================

# 如果当前环境中没有 Step 4 结果，则读取
if (!exists("model_ready_v1") || !exists("model_features_final_v1_z")) {
  load("AMI_NOAF_step4_impute_transform_standardize.RData")
}

# 1. 分成训练集和外部探索性验证集
train_mimic <- model_ready_v1[model_ready_v1$cohort_source == "MIMIC-IV", ]
test_eicu   <- model_ready_v1[model_ready_v1$cohort_source == "eICU", ]

cat("MIMIC-IV训练集：", nrow(train_mimic), "例\n")
cat("eICU验证集：", nrow(test_eicu), "例\n")


# 2. 建立模型公式
formula_core_logit_v1 <- as.formula(
  paste(
    "outcome_escalation_24h ~",
    paste(model_features_final_v1_z, collapse = " + ")
  )
)

cat("\n模型公式：\n")
print(formula_core_logit_v1)


# 3. 训练 logistic 模型
fit_core_logit_v1 <- glm(
  formula_core_logit_v1,
  data = train_mimic,
  family = binomial(link = "logit")
)

cat("\n模型是否收敛：\n")
print(fit_core_logit_v1$converged)

cat("\n模型summary：\n")
print(summary(fit_core_logit_v1))


# 4. 整理 OR、95%CI、P值
coef_summary <- summary(fit_core_logit_v1)$coefficients

or_table_core_v1 <- data.frame(
  variable = rownames(coef_summary),
  beta = coef_summary[, "Estimate"],
  se = coef_summary[, "Std. Error"],
  z = coef_summary[, "z value"],
  p = coef_summary[, "Pr(>|z|)"],
  stringsAsFactors = FALSE
)

or_table_core_v1$OR <- exp(or_table_core_v1$beta)
or_table_core_v1$CI_low <- exp(or_table_core_v1$beta - 1.96 * or_table_core_v1$se)
or_table_core_v1$CI_high <- exp(or_table_core_v1$beta + 1.96 * or_table_core_v1$se)

or_table_core_v1$beta <- round(or_table_core_v1$beta, 3)
or_table_core_v1$se <- round(or_table_core_v1$se, 3)
or_table_core_v1$z <- round(or_table_core_v1$z, 3)
or_table_core_v1$OR <- round(or_table_core_v1$OR, 3)
or_table_core_v1$CI_low <- round(or_table_core_v1$CI_low, 3)
or_table_core_v1$CI_high <- round(or_table_core_v1$CI_high, 3)
or_table_core_v1$p <- signif(or_table_core_v1$p, 3)

cat("\nOR表：\n")
print(or_table_core_v1)


# 5. 预测 MIMIC-IV 和 eICU 风险
train_mimic$pred_core_logit_v1 <- predict(
  fit_core_logit_v1,
  newdata = train_mimic,
  type = "response"
)

test_eicu$pred_core_logit_v1 <- predict(
  fit_core_logit_v1,
  newdata = test_eicu,
  type = "response"
)

# 合并预测结果
pred_all_core_logit_v1 <- rbind(train_mimic, test_eicu)


# 6. 自定义AUC函数，不依赖额外R包
calc_auc <- function(y, pred) {
  ok <- !is.na(y) & !is.na(pred)
  y <- y[ok]
  pred <- pred[ok]
  
  if (length(unique(y)) < 2) {
    return(NA_real_)
  }
  
  n_pos <- sum(y == 1)
  n_neg <- sum(y == 0)
  
  ranks <- rank(pred, ties.method = "average")
  auc <- (sum(ranks[y == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  
  return(as.numeric(auc))
}

calc_brier <- function(y, pred) {
  mean((pred - y)^2, na.rm = TRUE)
}

logit_safe <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

calc_calibration <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  
  # calibration intercept: y ~ offset(lp)
  fit_intercept <- glm(y ~ offset(lp), data = dat, family = binomial())
  
  # calibration slope: y ~ lp
  fit_slope <- glm(y ~ lp, data = dat, family = binomial())
  
  out <- data.frame(
    calibration_intercept = as.numeric(coef(fit_intercept)[1]),
    calibration_slope = as.numeric(coef(fit_slope)[2])
  )
  
  return(out)
}


# 7. 计算性能指标
performance_one_cohort <- function(dat, cohort_name) {
  y <- dat$outcome_escalation_24h
  pred <- dat$pred_core_logit_v1
  
  cal <- calc_calibration(y, pred)
  
  out <- data.frame(
    cohort_source = cohort_name,
    n = nrow(dat),
    event_n = sum(y == 1, na.rm = TRUE),
    event_pct = round(100 * mean(y == 1, na.rm = TRUE), 2),
    pred_mean = round(mean(pred, na.rm = TRUE), 3),
    pred_median = round(median(pred, na.rm = TRUE), 3),
    pred_min = round(min(pred, na.rm = TRUE), 3),
    pred_max = round(max(pred, na.rm = TRUE), 3),
    auc = round(calc_auc(y, pred), 3),
    brier = round(calc_brier(y, pred), 3),
    calibration_intercept = round(cal$calibration_intercept, 3),
    calibration_slope = round(cal$calibration_slope, 3)
  )
  
  return(out)
}

performance_core_logit_v1 <- rbind(
  performance_one_cohort(train_mimic, "MIMIC-IV"),
  performance_one_cohort(test_eicu, "eICU")
)

cat("\n模型性能：\n")
print(performance_core_logit_v1)


# 8. 预测风险分布
risk_distribution_core_logit_v1 <- do.call(
  rbind,
  lapply(c("MIMIC-IV", "eICU"), function(coh) {
    sub <- pred_all_core_logit_v1[pred_all_core_logit_v1$cohort_source == coh, ]
    data.frame(
      cohort_source = coh,
      n = nrow(sub),
      mean_pred = round(mean(sub$pred_core_logit_v1), 3),
      sd_pred = round(sd(sub$pred_core_logit_v1), 3),
      min_pred = round(min(sub$pred_core_logit_v1), 3),
      q1_pred = round(quantile(sub$pred_core_logit_v1, 0.25), 3),
      median_pred = round(median(sub$pred_core_logit_v1), 3),
      q3_pred = round(quantile(sub$pred_core_logit_v1, 0.75), 3),
      max_pred = round(max(sub$pred_core_logit_v1), 3)
    )
  })
)

cat("\n预测风险分布：\n")
print(risk_distribution_core_logit_v1)


# 9. 按预测风险五分位分层，查看观察事件率
risk_group_summary <- function(dat, cohort_name, group_n = 5) {
  dat2 <- dat
  
  # 分位数切点，避免重复切点报错
  probs <- seq(0, 1, length.out = group_n + 1)
  cuts <- unique(quantile(dat2$pred_core_logit_v1, probs = probs, na.rm = TRUE))
  
  if (length(cuts) <= 2) {
    dat2$risk_group <- 1
  } else {
    dat2$risk_group <- cut(
      dat2$pred_core_logit_v1,
      breaks = cuts,
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  
  out <- aggregate(
    cbind(
      n = dat2$outcome_escalation_24h,
      event_n = dat2$outcome_escalation_24h,
      pred_mean = dat2$pred_core_logit_v1
    ) ~ risk_group,
    data = dat2,
    FUN = function(x) c(length = length(x), sum = sum(x), mean = mean(x))
  )
  
  # 上面aggregate会生成矩阵，不太好读，重新手动写
  out2 <- do.call(
    rbind,
    lapply(sort(unique(dat2$risk_group)), function(g) {
      sub <- dat2[dat2$risk_group == g, ]
      data.frame(
        cohort_source = cohort_name,
        risk_group = g,
        n = nrow(sub),
        event_n = sum(sub$outcome_escalation_24h == 1),
        observed_event_pct = round(100 * mean(sub$outcome_escalation_24h == 1), 2),
        mean_pred_pct = round(100 * mean(sub$pred_core_logit_v1), 2),
        min_pred_pct = round(100 * min(sub$pred_core_logit_v1), 2),
        max_pred_pct = round(100 * max(sub$pred_core_logit_v1), 2)
      )
    })
  )
  
  rownames(out2) <- NULL
  return(out2)
}

risk_group_mimic_v1 <- risk_group_summary(train_mimic, "MIMIC-IV", group_n = 5)
risk_group_eicu_v1  <- risk_group_summary(test_eicu, "eICU", group_n = 5)

risk_group_summary_core_logit_v1 <- rbind(
  risk_group_mimic_v1,
  risk_group_eicu_v1
)

cat("\n风险分层结果：\n")
print(risk_group_summary_core_logit_v1)


# 10. 找出绝对beta最大的变量
or_table_no_intercept <- or_table_core_v1[or_table_core_v1$variable != "(Intercept)", ]
or_table_no_intercept$abs_beta <- abs(or_table_no_intercept$beta)
top_predictors_core_logit_v1 <- or_table_no_intercept[
  order(-or_table_no_intercept$abs_beta),
]

cat("\n按绝对beta排序的变量：\n")
print(top_predictors_core_logit_v1)


# 11. 保存 Step 5 结果
save(
  fit_core_logit_v1,
  formula_core_logit_v1,
  or_table_core_v1,
  performance_core_logit_v1,
  risk_distribution_core_logit_v1,
  risk_group_summary_core_logit_v1,
  top_predictors_core_logit_v1,
  train_mimic,
  test_eicu,
  pred_all_core_logit_v1,
  file = "AMI_NOAF_step5_core_logit_v1.RData"
)

cat("\nStep 5完成：已保存为 AMI_NOAF_step5_core_logit_v1.RData\n")

# ============================================================
# Step 6: Bootstrap internal validation in MIMIC-IV
# ============================================================

# 如果当前环境中没有 Step 5 结果，则读取
if (!exists("fit_core_logit_v1") || !exists("train_mimic")) {
  load("AMI_NOAF_step5_core_logit_v1.RData")
}

# 1. 再定义一次性能函数，避免环境中函数丢失
calc_auc <- function(y, pred) {
  ok <- !is.na(y) & !is.na(pred)
  y <- y[ok]
  pred <- pred[ok]
  
  if (length(unique(y)) < 2) {
    return(NA_real_)
  }
  
  n_pos <- sum(y == 1)
  n_neg <- sum(y == 0)
  
  ranks <- rank(pred, ties.method = "average")
  auc <- (sum(ranks[y == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  
  return(as.numeric(auc))
}

calc_brier <- function(y, pred) {
  mean((pred - y)^2, na.rm = TRUE)
}

logit_safe <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

calc_calibration_slope <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  
  fit <- tryCatch(
    glm(y ~ lp, data = dat, family = binomial()),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(NA_real_)
  }
  
  return(as.numeric(coef(fit)[2]))
}

calc_calibration_intercept <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  
  fit <- tryCatch(
    glm(y ~ offset(lp), data = dat, family = binomial()),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(NA_real_)
  }
  
  return(as.numeric(coef(fit)[1]))
}


# 2. 计算原始表观性能
pred_train_original <- predict(
  fit_core_logit_v1,
  newdata = train_mimic,
  type = "response"
)

apparent_performance_original <- data.frame(
  auc = calc_auc(train_mimic$outcome_escalation_24h, pred_train_original),
  brier = calc_brier(train_mimic$outcome_escalation_24h, pred_train_original),
  calibration_intercept = calc_calibration_intercept(train_mimic$outcome_escalation_24h, pred_train_original),
  calibration_slope = calc_calibration_slope(train_mimic$outcome_escalation_24h, pred_train_original)
)

cat("\n原始表观性能：\n")
print(round(apparent_performance_original, 3))


# 3. Bootstrap内部验证
set.seed(20260627)

B <- 300   # 如果电脑慢，可以先改成100；正式结果建议300或500
n_train <- nrow(train_mimic)

bootstrap_results <- data.frame()

for (b in 1:B) {
  
  if (b %% 50 == 0) {
    cat("Bootstrap iteration:", b, "/", B, "\n")
  }
  
  boot_idx <- sample(seq_len(n_train), size = n_train, replace = TRUE)
  boot_data <- train_mimic[boot_idx, ]
  
  # 确保bootstrap样本中有事件和非事件
  if (length(unique(boot_data$outcome_escalation_24h)) < 2) {
    next
  }
  
  fit_b <- tryCatch(
    glm(
      formula_core_logit_v1,
      data = boot_data,
      family = binomial(link = "logit")
    ),
    error = function(e) NULL
  )
  
  if (is.null(fit_b)) {
    next
  }
  
  # bootstrap样本上的表观性能
  pred_boot_apparent <- tryCatch(
    predict(fit_b, newdata = boot_data, type = "response"),
    error = function(e) rep(NA_real_, nrow(boot_data))
  )
  
  # 原始MIMIC样本上的测试性能
  pred_boot_test <- tryCatch(
    predict(fit_b, newdata = train_mimic, type = "response"),
    error = function(e) rep(NA_real_, nrow(train_mimic))
  )
  
  auc_app <- calc_auc(boot_data$outcome_escalation_24h, pred_boot_apparent)
  auc_test <- calc_auc(train_mimic$outcome_escalation_24h, pred_boot_test)
  
  brier_app <- calc_brier(boot_data$outcome_escalation_24h, pred_boot_apparent)
  brier_test <- calc_brier(train_mimic$outcome_escalation_24h, pred_boot_test)
  
  slope_app <- calc_calibration_slope(boot_data$outcome_escalation_24h, pred_boot_apparent)
  slope_test <- calc_calibration_slope(train_mimic$outcome_escalation_24h, pred_boot_test)
  
  intercept_app <- calc_calibration_intercept(boot_data$outcome_escalation_24h, pred_boot_apparent)
  intercept_test <- calc_calibration_intercept(train_mimic$outcome_escalation_24h, pred_boot_test)
  
  bootstrap_results <- rbind(
    bootstrap_results,
    data.frame(
      iteration = b,
      
      auc_app = auc_app,
      auc_test = auc_test,
      auc_optimism = auc_app - auc_test,
      
      brier_app = brier_app,
      brier_test = brier_test,
      brier_optimism = brier_app - brier_test,
      
      slope_app = slope_app,
      slope_test = slope_test,
      slope_optimism = slope_app - slope_test,
      
      intercept_app = intercept_app,
      intercept_test = intercept_test,
      intercept_optimism = intercept_app - intercept_test
    )
  )
}

cat("\nBootstrap有效迭代次数：\n")
print(nrow(bootstrap_results))


# 4. 计算平均乐观偏倚
optimism_summary <- data.frame(
  metric = c("auc", "brier", "calibration_slope", "calibration_intercept"),
  apparent = c(
    apparent_performance_original$auc,
    apparent_performance_original$brier,
    apparent_performance_original$calibration_slope,
    apparent_performance_original$calibration_intercept
  ),
  mean_optimism = c(
    mean(bootstrap_results$auc_optimism, na.rm = TRUE),
    mean(bootstrap_results$brier_optimism, na.rm = TRUE),
    mean(bootstrap_results$slope_optimism, na.rm = TRUE),
    mean(bootstrap_results$intercept_optimism, na.rm = TRUE)
  )
)

optimism_summary$optimism_corrected <- optimism_summary$apparent - optimism_summary$mean_optimism

optimism_summary$apparent <- round(optimism_summary$apparent, 3)
optimism_summary$mean_optimism <- round(optimism_summary$mean_optimism, 3)
optimism_summary$optimism_corrected <- round(optimism_summary$optimism_corrected, 3)

cat("\n乐观校正性能：\n")
print(optimism_summary)


# 5. Bootstrap测试性能分布
bootstrap_test_distribution <- data.frame(
  metric = c("auc_test", "brier_test", "slope_test", "intercept_test"),
  mean = c(
    mean(bootstrap_results$auc_test, na.rm = TRUE),
    mean(bootstrap_results$brier_test, na.rm = TRUE),
    mean(bootstrap_results$slope_test, na.rm = TRUE),
    mean(bootstrap_results$intercept_test, na.rm = TRUE)
  ),
  sd = c(
    sd(bootstrap_results$auc_test, na.rm = TRUE),
    sd(bootstrap_results$brier_test, na.rm = TRUE),
    sd(bootstrap_results$slope_test, na.rm = TRUE),
    sd(bootstrap_results$intercept_test, na.rm = TRUE)
  ),
  q025 = c(
    quantile(bootstrap_results$auc_test, 0.025, na.rm = TRUE),
    quantile(bootstrap_results$brier_test, 0.025, na.rm = TRUE),
    quantile(bootstrap_results$slope_test, 0.025, na.rm = TRUE),
    quantile(bootstrap_results$intercept_test, 0.025, na.rm = TRUE)
  ),
  q975 = c(
    quantile(bootstrap_results$auc_test, 0.975, na.rm = TRUE),
    quantile(bootstrap_results$brier_test, 0.975, na.rm = TRUE),
    quantile(bootstrap_results$slope_test, 0.975, na.rm = TRUE),
    quantile(bootstrap_results$intercept_test, 0.975, na.rm = TRUE)
  )
)

bootstrap_test_distribution[, c("mean", "sd", "q025", "q975")] <-
  round(bootstrap_test_distribution[, c("mean", "sd", "q025", "q975")], 3)

cat("\nBootstrap测试性能分布：\n")
print(bootstrap_test_distribution)


# 6. 保存 Step 6 结果
save(
  apparent_performance_original,
  bootstrap_results,
  optimism_summary,
  bootstrap_test_distribution,
  file = "AMI_NOAF_step6_bootstrap_internal_validation.RData"
)

cat("\nStep 6完成：已保存为 AMI_NOAF_step6_bootstrap_internal_validation.RData\n")

# ============================================================
# Step 7: External sensitivity validation with bootstrap CI
# ============================================================

# 如果当前环境中没有 Step 5 结果，则读取
if (!exists("fit_core_logit_v1") || !exists("train_mimic") || !exists("test_eicu")) {
  load("AMI_NOAF_step5_core_logit_v1.RData")
}

# 1. 确保预测概率存在
if (!"pred_core_logit_v1" %in% names(train_mimic)) {
  train_mimic$pred_core_logit_v1 <- predict(
    fit_core_logit_v1,
    newdata = train_mimic,
    type = "response"
  )
}

if (!"pred_core_logit_v1" %in% names(test_eicu)) {
  test_eicu$pred_core_logit_v1 <- predict(
    fit_core_logit_v1,
    newdata = test_eicu,
    type = "response"
  )
}

# 2. 定义性能函数
calc_auc <- function(y, pred) {
  ok <- !is.na(y) & !is.na(pred)
  y <- y[ok]
  pred <- pred[ok]
  
  if (length(unique(y)) < 2) {
    return(NA_real_)
  }
  
  n_pos <- sum(y == 1)
  n_neg <- sum(y == 0)
  
  ranks <- rank(pred, ties.method = "average")
  auc <- (sum(ranks[y == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  
  return(as.numeric(auc))
}

calc_brier <- function(y, pred) {
  mean((pred - y)^2, na.rm = TRUE)
}

logit_safe <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

expit <- function(x) {
  1 / (1 + exp(-x))
}

calc_calibration_intercept <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  
  fit <- tryCatch(
    glm(y ~ offset(lp), data = dat, family = binomial()),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(NA_real_)
  }
  
  return(as.numeric(coef(fit)[1]))
}

calc_calibration_slope <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  
  fit <- tryCatch(
    glm(y ~ lp, data = dat, family = binomial()),
    error = function(e) NULL
  )
  
  if (is.null(fit)) {
    return(NA_real_)
  }
  
  return(as.numeric(coef(fit)[2]))
}

calc_performance <- function(dat, pred_col = "pred_core_logit_v1") {
  y <- dat$outcome_escalation_24h
  pred <- dat[[pred_col]]
  
  data.frame(
    n = nrow(dat),
    event_n = sum(y == 1, na.rm = TRUE),
    event_pct = 100 * mean(y == 1, na.rm = TRUE),
    mean_pred = mean(pred, na.rm = TRUE),
    auc = calc_auc(y, pred),
    brier = calc_brier(y, pred),
    calibration_intercept = calc_calibration_intercept(y, pred),
    calibration_slope = calc_calibration_slope(y, pred)
  )
}

# 3. 原始性能
performance_mimic_original <- calc_performance(train_mimic)
performance_eicu_original <- calc_performance(test_eicu)

performance_original_step7 <- rbind(
  cbind(cohort_source = "MIMIC-IV", performance_mimic_original),
  cbind(cohort_source = "eICU", performance_eicu_original)
)

# 数字美化
performance_original_step7_print <- performance_original_step7
num_cols <- setdiff(names(performance_original_step7_print), "cohort_source")
performance_original_step7_print[num_cols] <- lapply(
  performance_original_step7_print[num_cols],
  function(x) round(as.numeric(x), 3)
)

cat("\n原始性能：\n")
print(performance_original_step7_print)


# 4. Bootstrap CI函数
bootstrap_performance_ci <- function(dat, cohort_name, B = 1000, seed = 20260627) {
  
  set.seed(seed)
  n <- nrow(dat)
  
  boot_res <- data.frame()
  
  for (b in seq_len(B)) {
    idx <- sample(seq_len(n), size = n, replace = TRUE)
    boot_dat <- dat[idx, ]
    
    # 如果重采样后只有一种结局，跳过
    if (length(unique(boot_dat$outcome_escalation_24h)) < 2) {
      next
    }
    
    perf_b <- tryCatch(
      calc_performance(boot_dat),
      error = function(e) NULL
    )
    
    if (is.null(perf_b)) {
      next
    }
    
    boot_res <- rbind(
      boot_res,
      data.frame(
        iteration = b,
        auc = perf_b$auc,
        brier = perf_b$brier,
        calibration_intercept = perf_b$calibration_intercept,
        calibration_slope = perf_b$calibration_slope,
        mean_pred = perf_b$mean_pred,
        event_pct = perf_b$event_pct
      )
    )
  }
  
  # 原始点估计
  perf0 <- calc_performance(dat)
  
  out <- data.frame(
    cohort_source = cohort_name,
    metric = c(
      "auc",
      "brier",
      "calibration_intercept",
      "calibration_slope",
      "mean_pred",
      "event_pct"
    ),
    estimate = c(
      perf0$auc,
      perf0$brier,
      perf0$calibration_intercept,
      perf0$calibration_slope,
      perf0$mean_pred,
      perf0$event_pct
    ),
    ci_low = c(
      quantile(boot_res$auc, 0.025, na.rm = TRUE),
      quantile(boot_res$brier, 0.025, na.rm = TRUE),
      quantile(boot_res$calibration_intercept, 0.025, na.rm = TRUE),
      quantile(boot_res$calibration_slope, 0.025, na.rm = TRUE),
      quantile(boot_res$mean_pred, 0.025, na.rm = TRUE),
      quantile(boot_res$event_pct, 0.025, na.rm = TRUE)
    ),
    ci_high = c(
      quantile(boot_res$auc, 0.975, na.rm = TRUE),
      quantile(boot_res$brier, 0.975, na.rm = TRUE),
      quantile(boot_res$calibration_intercept, 0.975, na.rm = TRUE),
      quantile(boot_res$calibration_slope, 0.975, na.rm = TRUE),
      quantile(boot_res$mean_pred, 0.975, na.rm = TRUE),
      quantile(boot_res$event_pct, 0.975, na.rm = TRUE)
    ),
    valid_bootstrap_n = nrow(boot_res)
  )
  
  out$estimate <- round(out$estimate, 3)
  out$ci_low <- round(out$ci_low, 3)
  out$ci_high <- round(out$ci_high, 3)
  
  return(list(summary = out, boot = boot_res))
}

# 5. 分别计算MIMIC-IV和eICU 95% CI
# 如果电脑较慢，可以先把 B = 500；正式结果建议1000
mimic_ci_obj <- bootstrap_performance_ci(
  train_mimic,
  cohort_name = "MIMIC-IV",
  B = 1000,
  seed = 20260627
)

eicu_ci_obj <- bootstrap_performance_ci(
  test_eicu,
  cohort_name = "eICU",
  B = 1000,
  seed = 20260628
)

performance_ci_step7 <- rbind(
  mimic_ci_obj$summary,
  eicu_ci_obj$summary
)

cat("\n性能指标Bootstrap 95% CI：\n")
print(performance_ci_step7)


# 6. eICU校准诊断：原模型、只校准截距、截距+斜率校准
eicu_lp_original <- logit_safe(test_eicu$pred_core_logit_v1)

fit_eicu_intercept_update <- glm(
  outcome_escalation_24h ~ offset(eicu_lp_original),
  data = test_eicu,
  family = binomial()
)

fit_eicu_logistic_recalibration <- glm(
  outcome_escalation_24h ~ eicu_lp_original,
  data = test_eicu,
  family = binomial()
)

eicu_calibration_intercept <- as.numeric(coef(fit_eicu_intercept_update)[1])
eicu_recalibration_intercept <- as.numeric(coef(fit_eicu_logistic_recalibration)[1])
eicu_recalibration_slope <- as.numeric(coef(fit_eicu_logistic_recalibration)[2])

# 只更新截距后的预测概率
test_eicu$pred_intercept_updated <- expit(eicu_calibration_intercept + eicu_lp_original)

# 截距+斜率重新校准后的预测概率
test_eicu$pred_logistic_recalibrated <- expit(
  eicu_recalibration_intercept + eicu_recalibration_slope * eicu_lp_original
)

eicu_recalibration_summary <- rbind(
  data.frame(
    model = "original_MIMIC_model",
    auc = calc_auc(test_eicu$outcome_escalation_24h, test_eicu$pred_core_logit_v1),
    brier = calc_brier(test_eicu$outcome_escalation_24h, test_eicu$pred_core_logit_v1),
    mean_pred = mean(test_eicu$pred_core_logit_v1),
    calibration_intercept = calc_calibration_intercept(
      test_eicu$outcome_escalation_24h,
      test_eicu$pred_core_logit_v1
    ),
    calibration_slope = calc_calibration_slope(
      test_eicu$outcome_escalation_24h,
      test_eicu$pred_core_logit_v1
    )
  ),
  data.frame(
    model = "intercept_updated",
    auc = calc_auc(test_eicu$outcome_escalation_24h, test_eicu$pred_intercept_updated),
    brier = calc_brier(test_eicu$outcome_escalation_24h, test_eicu$pred_intercept_updated),
    mean_pred = mean(test_eicu$pred_intercept_updated),
    calibration_intercept = calc_calibration_intercept(
      test_eicu$outcome_escalation_24h,
      test_eicu$pred_intercept_updated
    ),
    calibration_slope = calc_calibration_slope(
      test_eicu$outcome_escalation_24h,
      test_eicu$pred_intercept_updated
    )
  ),
  data.frame(
    model = "logistic_recalibrated",
    auc = calc_auc(test_eicu$outcome_escalation_24h, test_eicu$pred_logistic_recalibrated),
    brier = calc_brier(test_eicu$outcome_escalation_24h, test_eicu$pred_logistic_recalibrated),
    mean_pred = mean(test_eicu$pred_logistic_recalibrated),
    calibration_intercept = calc_calibration_intercept(
      test_eicu$outcome_escalation_24h,
      test_eicu$pred_logistic_recalibrated
    ),
    calibration_slope = calc_calibration_slope(
      test_eicu$outcome_escalation_24h,
      test_eicu$pred_logistic_recalibrated
    )
  )
)

eicu_recalibration_summary[, -1] <- round(eicu_recalibration_summary[, -1], 3)

cat("\neICU校准诊断与再校准结果：\n")
print(eicu_recalibration_summary)


# 7. 校准分组表：按预测概率五分位
calibration_group_table <- function(dat, pred_col, cohort_name, group_n = 5) {
  
  dat2 <- dat
  pred <- dat2[[pred_col]]
  
  cuts <- unique(quantile(pred, probs = seq(0, 1, length.out = group_n + 1), na.rm = TRUE))
  
  if (length(cuts) <= 2) {
    dat2$risk_group <- 1
  } else {
    dat2$risk_group <- cut(
      pred,
      breaks = cuts,
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  
  out <- do.call(
    rbind,
    lapply(sort(unique(dat2$risk_group)), function(g) {
      sub <- dat2[dat2$risk_group == g, ]
      data.frame(
        cohort_source = cohort_name,
        pred_col = pred_col,
        risk_group = g,
        n = nrow(sub),
        event_n = sum(sub$outcome_escalation_24h == 1),
        observed_event_pct = round(100 * mean(sub$outcome_escalation_24h == 1), 2),
        mean_pred_pct = round(100 * mean(sub[[pred_col]]), 2),
        min_pred_pct = round(100 * min(sub[[pred_col]]), 2),
        max_pred_pct = round(100 * max(sub[[pred_col]]), 2)
      )
    })
  )
  
  rownames(out) <- NULL
  return(out)
}

calibration_group_mimic_original <- calibration_group_table(
  train_mimic,
  pred_col = "pred_core_logit_v1",
  cohort_name = "MIMIC-IV",
  group_n = 5
)

calibration_group_eicu_original <- calibration_group_table(
  test_eicu,
  pred_col = "pred_core_logit_v1",
  cohort_name = "eICU",
  group_n = 5
)

calibration_group_eicu_intercept_updated <- calibration_group_table(
  test_eicu,
  pred_col = "pred_intercept_updated",
  cohort_name = "eICU_intercept_updated",
  group_n = 5
)

calibration_group_step7 <- rbind(
  calibration_group_mimic_original,
  calibration_group_eicu_original,
  calibration_group_eicu_intercept_updated
)

cat("\n校准/风险分组表：\n")
print(calibration_group_step7)


# 8. 保存 Step 7 结果
save(
  performance_original_step7,
  performance_ci_step7,
  mimic_ci_obj,
  eicu_ci_obj,
  fit_eicu_intercept_update,
  fit_eicu_logistic_recalibration,
  eicu_calibration_intercept,
  eicu_recalibration_intercept,
  eicu_recalibration_slope,
  eicu_recalibration_summary,
  calibration_group_step7,
  train_mimic,
  test_eicu,
  file = "AMI_NOAF_step7_external_validation_ci.RData"
)

cat("\nStep 7完成：已保存为 AMI_NOAF_step7_external_validation_ci.RData\n")

# ============================================================
# Step 8: Compare full, reduced, and sensitivity models
# ============================================================

# 如果当前环境中没有 Step 5 结果，则读取
if (!exists("model_ready_v1") || !exists("model_features_final_v1_z")) {
  load("AMI_NOAF_step4_impute_transform_standardize.RData")
}
if (!exists("fit_core_logit_v1") || !exists("train_mimic") || !exists("test_eicu")) {
  load("AMI_NOAF_step5_core_logit_v1.RData")
}

# 1. 确保数据存在
train_mimic <- model_ready_v1[model_ready_v1$cohort_source == "MIMIC-IV", ]
test_eicu   <- model_ready_v1[model_ready_v1$cohort_source == "eICU", ]

# 2. 定义性能函数
calc_auc <- function(y, pred) {
  ok <- !is.na(y) & !is.na(pred)
  y <- y[ok]
  pred <- pred[ok]
  
  if (length(unique(y)) < 2) return(NA_real_)
  
  n_pos <- sum(y == 1)
  n_neg <- sum(y == 0)
  ranks <- rank(pred, ties.method = "average")
  auc <- (sum(ranks[y == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  return(as.numeric(auc))
}

calc_brier <- function(y, pred) {
  mean((pred - y)^2, na.rm = TRUE)
}

logit_safe <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

calc_calibration_intercept <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  fit <- tryCatch(glm(y ~ offset(lp), data = dat, family = binomial()), error = function(e) NULL)
  if (is.null(fit)) return(NA_real_)
  as.numeric(coef(fit)[1])
}

calc_calibration_slope <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  fit <- tryCatch(glm(y ~ lp, data = dat, family = binomial()), error = function(e) NULL)
  if (is.null(fit)) return(NA_real_)
  as.numeric(coef(fit)[2])
}

get_perf <- function(dat, pred_col) {
  y <- dat$outcome_escalation_24h
  pred <- dat[[pred_col]]
  
  data.frame(
    n = nrow(dat),
    event_n = sum(y == 1),
    event_pct = round(100 * mean(y == 1), 2),
    mean_pred = round(mean(pred), 3),
    auc = round(calc_auc(y, pred), 3),
    brier = round(calc_brier(y, pred), 3),
    calibration_intercept = round(calc_calibration_intercept(y, pred), 3),
    calibration_slope = round(calc_calibration_slope(y, pred), 3)
  )
}

# 3. 定义候选模型变量
model_var_sets <- list(
  full_core_15 = c(
    "age_z",
    "male",
    "log1p_hours_from_icu_to_noaf_z",
    "hr_mean_pre6_z",
    "map_min_pre6_z",
    "rr_mean_pre6_z",
    "spo2_min_pre6_z",
    "bicarbonate_min_pre24_z",
    "log1p_creatinine_max_pre24_z",
    "log1p_bun_max_pre24_z",
    "potassium_max_pre24_z",
    "log1p_wbc_max_pre24_z",
    "hemoglobin_min_pre24_z",
    "log1p_platelet_min_pre24_z",
    "vaso_agent_count_pre6_z"
  ),
  
  no_spo2_14 = c(
    "age_z",
    "male",
    "log1p_hours_from_icu_to_noaf_z",
    "hr_mean_pre6_z",
    "map_min_pre6_z",
    "rr_mean_pre6_z",
    "bicarbonate_min_pre24_z",
    "log1p_creatinine_max_pre24_z",
    "log1p_bun_max_pre24_z",
    "potassium_max_pre24_z",
    "log1p_wbc_max_pre24_z",
    "hemoglobin_min_pre24_z",
    "log1p_platelet_min_pre24_z",
    "vaso_agent_count_pre6_z"
  ),
  
  clinical_reduced_8 = c(
    "age_z",
    "male",
    "hr_mean_pre6_z",
    "map_min_pre6_z",
    "bicarbonate_min_pre24_z",
    "log1p_wbc_max_pre24_z",
    "log1p_platelet_min_pre24_z",
    "vaso_agent_count_pre6_z"
  ),
  
  hemodynamic_only_5 = c(
    "age_z",
    "male",
    "hr_mean_pre6_z",
    "map_min_pre6_z",
    "vaso_agent_count_pre6_z"
  )
)

# 4. 训练和验证函数
fit_and_evaluate_model <- function(model_name, vars, train_dat, test_dat) {
  
  f <- as.formula(
    paste("outcome_escalation_24h ~", paste(vars, collapse = " + "))
  )
  
  fit <- glm(f, data = train_dat, family = binomial(link = "logit"))
  
  pred_col <- paste0("pred_", model_name)
  
  train_dat[[pred_col]] <- predict(fit, newdata = train_dat, type = "response")
  test_dat[[pred_col]]  <- predict(fit, newdata = test_dat, type = "response")
  
  perf_train <- get_perf(train_dat, pred_col)
  perf_test  <- get_perf(test_dat, pred_col)
  
  perf_train$model <- model_name
  perf_train$cohort_source <- "MIMIC-IV"
  perf_train$predictor_n <- length(vars)
  
  perf_test$model <- model_name
  perf_test$cohort_source <- "eICU"
  perf_test$predictor_n <- length(vars)
  
  # OR表
  coef_summary <- summary(fit)$coefficients
  or_tab <- data.frame(
    model = model_name,
    variable = rownames(coef_summary),
    beta = coef_summary[, "Estimate"],
    se = coef_summary[, "Std. Error"],
    z = coef_summary[, "z value"],
    p = coef_summary[, "Pr(>|z|)"],
    stringsAsFactors = FALSE
  )
  
  or_tab$OR <- exp(or_tab$beta)
  or_tab$CI_low <- exp(or_tab$beta - 1.96 * or_tab$se)
  or_tab$CI_high <- exp(or_tab$beta + 1.96 * or_tab$se)
  
  or_tab$beta <- round(or_tab$beta, 3)
  or_tab$se <- round(or_tab$se, 3)
  or_tab$z <- round(or_tab$z, 3)
  or_tab$p <- signif(or_tab$p, 3)
  or_tab$OR <- round(or_tab$OR, 3)
  or_tab$CI_low <- round(or_tab$CI_low, 3)
  or_tab$CI_high <- round(or_tab$CI_high, 3)
  
  return(
    list(
      fit = fit,
      formula = f,
      train = train_dat,
      test = test_dat,
      performance = rbind(perf_train, perf_test),
      or_table = or_tab
    )
  )
}

# 5. 运行四个模型
model_compare_results <- list()

for (mn in names(model_var_sets)) {
  cat("Fitting model:", mn, "\n")
  model_compare_results[[mn]] <- fit_and_evaluate_model(
    model_name = mn,
    vars = model_var_sets[[mn]],
    train_dat = train_mimic,
    test_dat = test_eicu
  )
}

# 6. 整理性能比较表
model_performance_compare <- do.call(
  rbind,
  lapply(model_compare_results, function(x) x$performance)
)

# 调整列顺序
model_performance_compare <- model_performance_compare[
  ,
  c(
    "model",
    "cohort_source",
    "predictor_n",
    "n",
    "event_n",
    "event_pct",
    "mean_pred",
    "auc",
    "brier",
    "calibration_intercept",
    "calibration_slope"
  )
]

rownames(model_performance_compare) <- NULL

cat("\n模型性能比较：\n")
print(model_performance_compare)

# 7. 整理OR表
model_or_compare <- do.call(
  rbind,
  lapply(model_compare_results, function(x) x$or_table)
)

rownames(model_or_compare) <- NULL

cat("\n模型OR汇总：\n")
print(model_or_compare)

# 8. AIC比较，仅限MIMIC-IV训练集
model_aic_compare <- data.frame(
  model = names(model_compare_results),
  predictor_n = sapply(names(model_compare_results), function(mn) length(model_var_sets[[mn]])),
  AIC = sapply(model_compare_results, function(x) AIC(x$fit)),
  BIC = sapply(model_compare_results, function(x) BIC(x$fit))
)

model_aic_compare$AIC <- round(model_aic_compare$AIC, 2)
model_aic_compare$BIC <- round(model_aic_compare$BIC, 2)

cat("\nMIMIC-IV训练集AIC/BIC比较：\n")
print(model_aic_compare)

# 9. 风险分层函数
risk_group_summary_model <- function(dat, pred_col, cohort_name, model_name, group_n = 5) {
  
  pred <- dat[[pred_col]]
  cuts <- unique(quantile(pred, probs = seq(0, 1, length.out = group_n + 1), na.rm = TRUE))
  
  dat2 <- dat
  
  if (length(cuts) <= 2) {
    dat2$risk_group <- 1
  } else {
    dat2$risk_group <- cut(
      pred,
      breaks = cuts,
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  
  out <- do.call(
    rbind,
    lapply(sort(unique(dat2$risk_group)), function(g) {
      sub <- dat2[dat2$risk_group == g, ]
      data.frame(
        model = model_name,
        cohort_source = cohort_name,
        risk_group = g,
        n = nrow(sub),
        event_n = sum(sub$outcome_escalation_24h == 1),
        observed_event_pct = round(100 * mean(sub$outcome_escalation_24h == 1), 2),
        mean_pred_pct = round(100 * mean(sub[[pred_col]]), 2)
      )
    })
  )
  
  rownames(out) <- NULL
  return(out)
}

risk_group_compare <- do.call(
  rbind,
  lapply(names(model_compare_results), function(mn) {
    pred_col <- paste0("pred_", mn)
    
    rbind(
      risk_group_summary_model(
        model_compare_results[[mn]]$train,
        pred_col,
        cohort_name = "MIMIC-IV",
        model_name = mn
      ),
      risk_group_summary_model(
        model_compare_results[[mn]]$test,
        pred_col,
        cohort_name = "eICU",
        model_name = mn
      )
    )
  })
)

cat("\n风险分层比较：\n")
print(risk_group_compare)

# 10. 保存 Step 8 结果
save(
  model_var_sets,
  model_compare_results,
  model_performance_compare,
  model_or_compare,
  model_aic_compare,
  risk_group_compare,
  file = "AMI_NOAF_step8_model_comparison.RData"
)

cat("\nStep 8完成：已保存为 AMI_NOAF_step8_model_comparison.RData\n")

# ============================================================
# Step 9: Final selected model - clinical_reduced_8
# ============================================================

# 如果当前环境中没有 Step 8 结果，则读取
if (!exists("model_compare_results") || !exists("model_var_sets")) {
  load("AMI_NOAF_step8_model_comparison.RData")
}

if (!exists("model_ready_v1")) {
  load("AMI_NOAF_step4_impute_transform_standardize.RData")
}

# 1. 定义最终主模型变量
final_model_name <- "clinical_reduced_8"

final_model_vars <- c(
  "age_z",
  "male",
  "hr_mean_pre6_z",
  "map_min_pre6_z",
  "bicarbonate_min_pre24_z",
  "log1p_wbc_max_pre24_z",
  "log1p_platelet_min_pre24_z",
  "vaso_agent_count_pre6_z"
)

train_mimic_final <- model_ready_v1[model_ready_v1$cohort_source == "MIMIC-IV", ]
test_eicu_final   <- model_ready_v1[model_ready_v1$cohort_source == "eICU", ]

cat("Final model:", final_model_name, "\n")
cat("训练集 MIMIC-IV:", nrow(train_mimic_final), "例\n")
cat("验证集 eICU:", nrow(test_eicu_final), "例\n")
cat("最终变量：\n")
print(final_model_vars)


# 2. 性能函数
calc_auc <- function(y, pred) {
  ok <- !is.na(y) & !is.na(pred)
  y <- y[ok]
  pred <- pred[ok]
  
  if (length(unique(y)) < 2) return(NA_real_)
  
  n_pos <- sum(y == 1)
  n_neg <- sum(y == 0)
  ranks <- rank(pred, ties.method = "average")
  auc <- (sum(ranks[y == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  
  return(as.numeric(auc))
}

calc_brier <- function(y, pred) {
  mean((pred - y)^2, na.rm = TRUE)
}

logit_safe <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

expit <- function(x) {
  1 / (1 + exp(-x))
}

calc_calibration_intercept <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  
  fit <- tryCatch(
    glm(y ~ offset(lp), data = dat, family = binomial()),
    error = function(e) NULL
  )
  
  if (is.null(fit)) return(NA_real_)
  as.numeric(coef(fit)[1])
}

calc_calibration_slope <- function(y, pred) {
  lp <- logit_safe(pred)
  dat <- data.frame(y = y, lp = lp)
  
  fit <- tryCatch(
    glm(y ~ lp, data = dat, family = binomial()),
    error = function(e) NULL
  )
  
  if (is.null(fit)) return(NA_real_)
  as.numeric(coef(fit)[2])
}

calc_performance <- function(dat, pred_col) {
  y <- dat$outcome_escalation_24h
  pred <- dat[[pred_col]]
  
  data.frame(
    n = nrow(dat),
    event_n = sum(y == 1),
    event_pct = 100 * mean(y == 1),
    mean_pred = mean(pred),
    auc = calc_auc(y, pred),
    brier = calc_brier(y, pred),
    calibration_intercept = calc_calibration_intercept(y, pred),
    calibration_slope = calc_calibration_slope(y, pred)
  )
}


# 3. 拟合最终主模型
final_formula <- as.formula(
  paste(
    "outcome_escalation_24h ~",
    paste(final_model_vars, collapse = " + ")
  )
)

final_fit <- glm(
  final_formula,
  data = train_mimic_final,
  family = binomial(link = "logit")
)

cat("\n最终模型是否收敛：\n")
print(final_fit$converged)

cat("\n最终模型公式：\n")
print(final_formula)


# 4. 最终OR表
coef_summary <- summary(final_fit)$coefficients

final_or_table <- data.frame(
  variable = rownames(coef_summary),
  beta = coef_summary[, "Estimate"],
  se = coef_summary[, "Std. Error"],
  z = coef_summary[, "z value"],
  p = coef_summary[, "Pr(>|z|)"],
  stringsAsFactors = FALSE
)

final_or_table$OR <- exp(final_or_table$beta)
final_or_table$CI_low <- exp(final_or_table$beta - 1.96 * final_or_table$se)
final_or_table$CI_high <- exp(final_or_table$beta + 1.96 * final_or_table$se)

final_or_table$beta <- round(final_or_table$beta, 3)
final_or_table$se <- round(final_or_table$se, 3)
final_or_table$z <- round(final_or_table$z, 3)
final_or_table$p <- signif(final_or_table$p, 3)
final_or_table$OR <- round(final_or_table$OR, 3)
final_or_table$CI_low <- round(final_or_table$CI_low, 3)
final_or_table$CI_high <- round(final_or_table$CI_high, 3)

cat("\n最终主模型OR表：\n")
print(final_or_table)


# 5. 预测MIMIC-IV和eICU
train_mimic_final$pred_final <- predict(
  final_fit,
  newdata = train_mimic_final,
  type = "response"
)

test_eicu_final$pred_final <- predict(
  final_fit,
  newdata = test_eicu_final,
  type = "response"
)

final_performance_original <- rbind(
  cbind(
    cohort_source = "MIMIC-IV",
    calc_performance(train_mimic_final, "pred_final")
  ),
  cbind(
    cohort_source = "eICU",
    calc_performance(test_eicu_final, "pred_final")
  )
)

final_performance_original_print <- final_performance_original
num_cols <- setdiff(names(final_performance_original_print), "cohort_source")
final_performance_original_print[num_cols] <- lapply(
  final_performance_original_print[num_cols],
  function(x) round(as.numeric(x), 3)
)

cat("\n最终主模型原始性能：\n")
print(final_performance_original_print)


# 6. MIMIC-IV Bootstrap内部验证
set.seed(20260627)

B_internal <- 300
n_train <- nrow(train_mimic_final)

internal_boot_results_final <- data.frame()

for (b in seq_len(B_internal)) {
  
  if (b %% 50 == 0) {
    cat("Internal bootstrap:", b, "/", B_internal, "\n")
  }
  
  boot_idx <- sample(seq_len(n_train), size = n_train, replace = TRUE)
  boot_data <- train_mimic_final[boot_idx, ]
  
  if (length(unique(boot_data$outcome_escalation_24h)) < 2) next
  
  fit_b <- tryCatch(
    glm(final_formula, data = boot_data, family = binomial(link = "logit")),
    error = function(e) NULL
  )
  
  if (is.null(fit_b)) next
  
  boot_data$pred_app <- predict(fit_b, newdata = boot_data, type = "response")
  train_mimic_final$pred_test_boot <- predict(fit_b, newdata = train_mimic_final, type = "response")
  
  internal_boot_results_final <- rbind(
    internal_boot_results_final,
    data.frame(
      iteration = b,
      
      auc_app = calc_auc(boot_data$outcome_escalation_24h, boot_data$pred_app),
      auc_test = calc_auc(train_mimic_final$outcome_escalation_24h, train_mimic_final$pred_test_boot),
      
      brier_app = calc_brier(boot_data$outcome_escalation_24h, boot_data$pred_app),
      brier_test = calc_brier(train_mimic_final$outcome_escalation_24h, train_mimic_final$pred_test_boot),
      
      slope_app = calc_calibration_slope(boot_data$outcome_escalation_24h, boot_data$pred_app),
      slope_test = calc_calibration_slope(train_mimic_final$outcome_escalation_24h, train_mimic_final$pred_test_boot),
      
      intercept_app = calc_calibration_intercept(boot_data$outcome_escalation_24h, boot_data$pred_app),
      intercept_test = calc_calibration_intercept(train_mimic_final$outcome_escalation_24h, train_mimic_final$pred_test_boot)
    )
  )
}

internal_boot_results_final$auc_optimism <- 
  internal_boot_results_final$auc_app - internal_boot_results_final$auc_test

internal_boot_results_final$brier_optimism <- 
  internal_boot_results_final$brier_app - internal_boot_results_final$brier_test

internal_boot_results_final$slope_optimism <- 
  internal_boot_results_final$slope_app - internal_boot_results_final$slope_test

internal_boot_results_final$intercept_optimism <- 
  internal_boot_results_final$intercept_app - internal_boot_results_final$intercept_test


apparent_final <- calc_performance(train_mimic_final, "pred_final")

final_internal_validation <- data.frame(
  metric = c("auc", "brier", "calibration_slope", "calibration_intercept"),
  apparent = c(
    apparent_final$auc,
    apparent_final$brier,
    apparent_final$calibration_slope,
    apparent_final$calibration_intercept
  ),
  mean_optimism = c(
    mean(internal_boot_results_final$auc_optimism, na.rm = TRUE),
    mean(internal_boot_results_final$brier_optimism, na.rm = TRUE),
    mean(internal_boot_results_final$slope_optimism, na.rm = TRUE),
    mean(internal_boot_results_final$intercept_optimism, na.rm = TRUE)
  )
)

final_internal_validation$optimism_corrected <-
  final_internal_validation$apparent - final_internal_validation$mean_optimism

final_internal_validation$apparent <- round(final_internal_validation$apparent, 3)
final_internal_validation$mean_optimism <- round(final_internal_validation$mean_optimism, 3)
final_internal_validation$optimism_corrected <- round(final_internal_validation$optimism_corrected, 3)

cat("\n最终主模型MIMIC-IV内部验证：\n")
print(final_internal_validation)


# 7. 外部验证Bootstrap 95%CI
bootstrap_external_ci <- function(dat, pred_col, cohort_name, B = 1000, seed = 20260628) {
  
  set.seed(seed)
  n <- nrow(dat)
  boot_res <- data.frame()
  
  for (b in seq_len(B)) {
    idx <- sample(seq_len(n), size = n, replace = TRUE)
    boot_dat <- dat[idx, ]
    
    if (length(unique(boot_dat$outcome_escalation_24h)) < 2) next
    
    perf_b <- tryCatch(
      calc_performance(boot_dat, pred_col),
      error = function(e) NULL
    )
    
    if (is.null(perf_b)) next
    
    boot_res <- rbind(
      boot_res,
      data.frame(
        iteration = b,
        auc = perf_b$auc,
        brier = perf_b$brier,
        calibration_intercept = perf_b$calibration_intercept,
        calibration_slope = perf_b$calibration_slope,
        mean_pred = perf_b$mean_pred,
        event_pct = perf_b$event_pct
      )
    )
  }
  
  perf0 <- calc_performance(dat, pred_col)
  
  out <- data.frame(
    cohort_source = cohort_name,
    metric = c(
      "auc",
      "brier",
      "calibration_intercept",
      "calibration_slope",
      "mean_pred",
      "event_pct"
    ),
    estimate = c(
      perf0$auc,
      perf0$brier,
      perf0$calibration_intercept,
      perf0$calibration_slope,
      perf0$mean_pred,
      perf0$event_pct
    ),
    ci_low = c(
      quantile(boot_res$auc, 0.025, na.rm = TRUE),
      quantile(boot_res$brier, 0.025, na.rm = TRUE),
      quantile(boot_res$calibration_intercept, 0.025, na.rm = TRUE),
      quantile(boot_res$calibration_slope, 0.025, na.rm = TRUE),
      quantile(boot_res$mean_pred, 0.025, na.rm = TRUE),
      quantile(boot_res$event_pct, 0.025, na.rm = TRUE)
    ),
    ci_high = c(
      quantile(boot_res$auc, 0.975, na.rm = TRUE),
      quantile(boot_res$brier, 0.975, na.rm = TRUE),
      quantile(boot_res$calibration_intercept, 0.975, na.rm = TRUE),
      quantile(boot_res$calibration_slope, 0.975, na.rm = TRUE),
      quantile(boot_res$mean_pred, 0.975, na.rm = TRUE),
      quantile(boot_res$event_pct, 0.975, na.rm = TRUE)
    ),
    valid_bootstrap_n = nrow(boot_res)
  )
  
  out$estimate <- round(out$estimate, 3)
  out$ci_low <- round(out$ci_low, 3)
  out$ci_high <- round(out$ci_high, 3)
  
  return(list(summary = out, boot = boot_res))
}

final_mimic_external_ci_obj <- bootstrap_external_ci(
  train_mimic_final,
  pred_col = "pred_final",
  cohort_name = "MIMIC-IV",
  B = 1000,
  seed = 20260627
)

final_eicu_external_ci_obj <- bootstrap_external_ci(
  test_eicu_final,
  pred_col = "pred_final",
  cohort_name = "eICU",
  B = 1000,
  seed = 20260628
)

final_performance_ci <- rbind(
  final_mimic_external_ci_obj$summary,
  final_eicu_external_ci_obj$summary
)

cat("\n最终主模型性能Bootstrap 95%CI：\n")
print(final_performance_ci)


# 8. 风险分层表
risk_group_table_final <- function(dat, pred_col, cohort_name, group_n = 5) {
  
  cuts <- unique(
    quantile(
      dat[[pred_col]],
      probs = seq(0, 1, length.out = group_n + 1),
      na.rm = TRUE
    )
  )
  
  dat2 <- dat
  
  if (length(cuts) <= 2) {
    dat2$risk_group <- 1
  } else {
    dat2$risk_group <- cut(
      dat2[[pred_col]],
      breaks = cuts,
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  
  out <- do.call(
    rbind,
    lapply(sort(unique(dat2$risk_group)), function(g) {
      sub <- dat2[dat2$risk_group == g, ]
      data.frame(
        cohort_source = cohort_name,
        risk_group = g,
        n = nrow(sub),
        event_n = sum(sub$outcome_escalation_24h == 1),
        observed_event_pct = round(100 * mean(sub$outcome_escalation_24h == 1), 2),
        mean_pred_pct = round(100 * mean(sub[[pred_col]]), 2),
        min_pred_pct = round(100 * min(sub[[pred_col]]), 2),
        max_pred_pct = round(100 * max(sub[[pred_col]]), 2)
      )
    })
  )
  
  rownames(out) <- NULL
  return(out)
}

final_risk_group_table <- rbind(
  risk_group_table_final(train_mimic_final, "pred_final", "MIMIC-IV", 5),
  risk_group_table_final(test_eicu_final, "pred_final", "eICU", 5)
)

cat("\n最终主模型风险分层表：\n")
print(final_risk_group_table)


# 9. eICU截距更新
eicu_lp_final <- logit_safe(test_eicu_final$pred_final)

fit_eicu_final_intercept_update <- glm(
  outcome_escalation_24h ~ offset(eicu_lp_final),
  data = test_eicu_final,
  family = binomial()
)

fit_eicu_final_logistic_recalibration <- glm(
  outcome_escalation_24h ~ eicu_lp_final,
  data = test_eicu_final,
  family = binomial()
)

eicu_final_calibration_intercept <- as.numeric(coef(fit_eicu_final_intercept_update)[1])
eicu_final_recalibration_intercept <- as.numeric(coef(fit_eicu_final_logistic_recalibration)[1])
eicu_final_recalibration_slope <- as.numeric(coef(fit_eicu_final_logistic_recalibration)[2])

test_eicu_final$pred_final_intercept_updated <- expit(
  eicu_final_calibration_intercept + eicu_lp_final
)

final_eicu_recalibration_summary <- rbind(
  data.frame(
    model = "original_final_model",
    auc = calc_auc(test_eicu_final$outcome_escalation_24h, test_eicu_final$pred_final),
    brier = calc_brier(test_eicu_final$outcome_escalation_24h, test_eicu_final$pred_final),
    mean_pred = mean(test_eicu_final$pred_final),
    calibration_intercept = calc_calibration_intercept(
      test_eicu_final$outcome_escalation_24h,
      test_eicu_final$pred_final
    ),
    calibration_slope = calc_calibration_slope(
      test_eicu_final$outcome_escalation_24h,
      test_eicu_final$pred_final
    )
  ),
  data.frame(
    model = "intercept_updated",
    auc = calc_auc(test_eicu_final$outcome_escalation_24h, test_eicu_final$pred_final_intercept_updated),
    brier = calc_brier(test_eicu_final$outcome_escalation_24h, test_eicu_final$pred_final_intercept_updated),
    mean_pred = mean(test_eicu_final$pred_final_intercept_updated),
    calibration_intercept = calc_calibration_intercept(
      test_eicu_final$outcome_escalation_24h,
      test_eicu_final$pred_final_intercept_updated
    ),
    calibration_slope = calc_calibration_slope(
      test_eicu_final$outcome_escalation_24h,
      test_eicu_final$pred_final_intercept_updated
    )
  )
)

final_eicu_recalibration_summary[, -1] <- round(final_eicu_recalibration_summary[, -1], 3)

cat("\n最终主模型eICU再校准结果：\n")
print(final_eicu_recalibration_summary)


# 10. 保存 Step 9 结果
save(
  final_model_name,
  final_model_vars,
  final_formula,
  final_fit,
  final_or_table,
  train_mimic_final,
  test_eicu_final,
  final_performance_original,
  final_performance_original_print,
  internal_boot_results_final,
  final_internal_validation,
  final_performance_ci,
  final_mimic_external_ci_obj,
  final_eicu_external_ci_obj,
  final_risk_group_table,
  eicu_final_calibration_intercept,
  eicu_final_recalibration_intercept,
  eicu_final_recalibration_slope,
  final_eicu_recalibration_summary,
  file = "AMI_NOAF_step9_final_clinical_reduced_model.RData"
)

cat("\nStep 9完成：已保存为 AMI_NOAF_step9_final_clinical_reduced_model.RData\n")

# ============================================================
# Step 10: Export final publication-ready result tables
# ============================================================

# 如果当前环境中没有 Step 9 结果，则读取
if (!exists("final_fit") || !exists("final_or_table")) {
  load("AMI_NOAF_step9_final_clinical_reduced_model.RData")
}

# 如果当前环境中没有 Step 8 模型比较结果，则读取
if (!exists("model_performance_compare")) {
  load("AMI_NOAF_step8_model_comparison.RData")
}

# 1. 创建结果输出文件夹
result_dir <- file.path(data_dir, "final_results")

if (!dir.exists(result_dir)) {
  dir.create(result_dir, recursive = TRUE)
}

cat("最终结果输出文件夹：\n")
print(result_dir)


# 2. 变量标签
var_label <- data.frame(
  variable = c(
    "(Intercept)",
    "age_z",
    "male",
    "hr_mean_pre6_z",
    "map_min_pre6_z",
    "bicarbonate_min_pre24_z",
    "log1p_wbc_max_pre24_z",
    "log1p_platelet_min_pre24_z",
    "vaso_agent_count_pre6_z"
  ),
  label = c(
    "Intercept",
    "Age, per 1-SD increase",
    "Male sex",
    "Mean heart rate within 6 h before NOAF/AFL, per 1-SD increase",
    "Minimum MAP within 6 h before NOAF/AFL, per 1-SD increase",
    "Minimum bicarbonate within 24 h before NOAF/AFL, per 1-SD increase",
    "Maximum WBC within 24 h before NOAF/AFL, log-transformed, per 1-SD increase",
    "Minimum platelet count within 24 h before NOAF/AFL, log-transformed, per 1-SD increase",
    "Number of vasoactive/inotropic agents within 6 h before NOAF/AFL, per 1-SD increase"
  ),
  stringsAsFactors = FALSE
)

# 3. 最终模型OR表
table_final_model_or <- merge(
  var_label,
  final_or_table,
  by = "variable",
  all.y = TRUE,
  sort = FALSE
)

table_final_model_or <- table_final_model_or[
  match(final_or_table$variable, table_final_model_or$variable),
  c("variable", "label", "beta", "se", "OR", "CI_low", "CI_high", "p")
]

table_final_model_or$OR_95CI <- paste0(
  table_final_model_or$OR,
  " (",
  table_final_model_or$CI_low,
  "-",
  table_final_model_or$CI_high,
  ")"
)

cat("\nTable: Final model OR\n")
print(table_final_model_or)


# 4. 最终模型性能表
# 把原始性能和Bootstrap CI合并成更适合论文的表
get_metric_ci <- function(ci_table, cohort, metric_name) {
  sub <- ci_table[
    ci_table$cohort_source == cohort & ci_table$metric == metric_name,
  ]
  
  if (nrow(sub) == 0) {
    return(NA_character_)
  }
  
  paste0(
    sub$estimate,
    " (",
    sub$ci_low,
    "-",
    sub$ci_high,
    ")"
  )
}

table_final_model_performance <- data.frame(
  cohort_source = c("MIMIC-IV", "eICU"),
  n = c(
    final_performance_original_print$n[final_performance_original_print$cohort_source == "MIMIC-IV"],
    final_performance_original_print$n[final_performance_original_print$cohort_source == "eICU"]
  ),
  event_n = c(
    final_performance_original_print$event_n[final_performance_original_print$cohort_source == "MIMIC-IV"],
    final_performance_original_print$event_n[final_performance_original_print$cohort_source == "eICU"]
  ),
  event_pct = c(
    final_performance_original_print$event_pct[final_performance_original_print$cohort_source == "MIMIC-IV"],
    final_performance_original_print$event_pct[final_performance_original_print$cohort_source == "eICU"]
  ),
  AUC_95CI = c(
    get_metric_ci(final_performance_ci, "MIMIC-IV", "auc"),
    get_metric_ci(final_performance_ci, "eICU", "auc")
  ),
  Brier_95CI = c(
    get_metric_ci(final_performance_ci, "MIMIC-IV", "brier"),
    get_metric_ci(final_performance_ci, "eICU", "brier")
  ),
  calibration_intercept_95CI = c(
    get_metric_ci(final_performance_ci, "MIMIC-IV", "calibration_intercept"),
    get_metric_ci(final_performance_ci, "eICU", "calibration_intercept")
  ),
  calibration_slope_95CI = c(
    get_metric_ci(final_performance_ci, "MIMIC-IV", "calibration_slope"),
    get_metric_ci(final_performance_ci, "eICU", "calibration_slope")
  ),
  mean_predicted_risk_95CI = c(
    get_metric_ci(final_performance_ci, "MIMIC-IV", "mean_pred"),
    get_metric_ci(final_performance_ci, "eICU", "mean_pred")
  ),
  stringsAsFactors = FALSE
)

cat("\nTable: Final model performance\n")
print(table_final_model_performance)


# 5. MIMIC-IV内部验证表
table_final_internal_validation <- final_internal_validation

cat("\nTable: Internal validation\n")
print(table_final_internal_validation)


# 6. 最终风险分层表
table_final_risk_groups <- final_risk_group_table

cat("\nTable: Final risk groups\n")
print(table_final_risk_groups)


# 7. 模型比较表
table_model_comparison <- model_performance_compare

cat("\nTable: Model comparison\n")
print(table_model_comparison)


# 8. 最终模型公式/系数表
final_coef <- coef(final_fit)

table_final_model_equation <- data.frame(
  term = names(final_coef),
  coefficient = as.numeric(final_coef),
  stringsAsFactors = FALSE
)

table_final_model_equation$coefficient <- round(
  table_final_model_equation$coefficient,
  6
)

table_final_model_equation <- merge(
  data.frame(variable = table_final_model_equation$term),
  var_label,
  by = "variable",
  all.x = TRUE,
  sort = FALSE
)

table_final_model_equation$term <- names(final_coef)
table_final_model_equation$coefficient <- round(as.numeric(final_coef), 6)

table_final_model_equation <- table_final_model_equation[
  ,
  c("term", "label", "coefficient")
]

cat("\nTable: Final model equation coefficients\n")
print(table_final_model_equation)


# 9. 生成可复制的模型公式文本
equation_text <- paste0(
  "logit(P) = ",
  round(final_coef[1], 6)
)

for (i in 2:length(final_coef)) {
  coef_i <- round(final_coef[i], 6)
  term_i <- names(final_coef)[i]
  
  if (coef_i >= 0) {
    equation_text <- paste0(equation_text, " + ", coef_i, " * ", term_i)
  } else {
    equation_text <- paste0(equation_text, " - ", abs(coef_i), " * ", term_i)
  }
}

equation_text <- paste0(
  equation_text,
  "\nP = 1 / (1 + exp(-logit(P)))"
)

cat("\n最终模型公式文本：\n")
cat(equation_text, "\n")


# 10. 导出CSV
write.csv(
  table_final_model_or,
  file = file.path(result_dir, "Table_final_model_OR.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_final_model_performance,
  file = file.path(result_dir, "Table_final_model_performance.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_final_internal_validation,
  file = file.path(result_dir, "Table_final_model_internal_validation.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_final_risk_groups,
  file = file.path(result_dir, "Table_final_model_risk_groups.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_model_comparison,
  file = file.path(result_dir, "Table_model_comparison.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_final_model_equation,
  file = file.path(result_dir, "Table_final_model_equation.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

writeLines(
  equation_text,
  con = file.path(result_dir, "Final_model_equation.txt"),
  useBytes = TRUE
)


# 11. 保存RData
save(
  table_final_model_or,
  table_final_model_performance,
  table_final_internal_validation,
  table_final_risk_groups,
  table_model_comparison,
  table_final_model_equation,
  equation_text,
  file = file.path(result_dir, "AMI_NOAF_step10_final_tables.RData")
)

cat("\nStep 10完成：最终结果表已导出至：\n")
print(result_dir)

cat("\n导出的文件：\n")
print(list.files(result_dir))

# ============================================================
# Step 11: Draw final publication-ready figures
# ============================================================

# 1. 读取最终模型结果
if (!exists("final_fit") || !exists("train_mimic_final") || !exists("test_eicu_final")) {
  load("AMI_NOAF_step9_final_clinical_reduced_model.RData")
}

if (!exists("table_model_comparison")) {
  load(file.path(data_dir, "final_results", "AMI_NOAF_step10_final_tables.RData"))
}

# 2. 创建图片输出文件夹
fig_dir <- file.path(data_dir, "final_results", "figures")

if (!dir.exists(fig_dir)) {
  dir.create(fig_dir, recursive = TRUE)
}

cat("图片输出文件夹：\n")
print(fig_dir)


# 3. 加载ggplot2
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)


# 4. 确保最终预测概率存在
if (!"pred_final" %in% names(train_mimic_final)) {
  train_mimic_final$pred_final <- predict(
    final_fit,
    newdata = train_mimic_final,
    type = "response"
  )
}

if (!"pred_final" %in% names(test_eicu_final)) {
  test_eicu_final$pred_final <- predict(
    final_fit,
    newdata = test_eicu_final,
    type = "response"
  )
}


# 5. 定义AUC和ROC函数
calc_auc <- function(y, pred) {
  ok <- !is.na(y) & !is.na(pred)
  y <- y[ok]
  pred <- pred[ok]
  
  if (length(unique(y)) < 2) return(NA_real_)
  
  n_pos <- sum(y == 1)
  n_neg <- sum(y == 0)
  ranks <- rank(pred, ties.method = "average")
  auc <- (sum(ranks[y == 1]) - n_pos * (n_pos + 1) / 2) / (n_pos * n_neg)
  
  return(as.numeric(auc))
}

make_roc_data <- function(y, pred, cohort_name) {
  ok <- !is.na(y) & !is.na(pred)
  y <- y[ok]
  pred <- pred[ok]
  
  thresholds <- sort(unique(pred), decreasing = TRUE)
  thresholds <- c(Inf, thresholds, -Inf)
  
  roc <- do.call(
    rbind,
    lapply(thresholds, function(t) {
      pred_class <- ifelse(pred >= t, 1, 0)
      
      tp <- sum(pred_class == 1 & y == 1)
      fp <- sum(pred_class == 1 & y == 0)
      tn <- sum(pred_class == 0 & y == 0)
      fn <- sum(pred_class == 0 & y == 1)
      
      sensitivity <- ifelse((tp + fn) == 0, NA, tp / (tp + fn))
      specificity <- ifelse((tn + fp) == 0, NA, tn / (tn + fp))
      
      data.frame(
        cohort_source = cohort_name,
        threshold = t,
        sensitivity = sensitivity,
        specificity = specificity,
        fpr = 1 - specificity
      )
    })
  )
  
  roc <- roc[!is.na(roc$sensitivity) & !is.na(roc$fpr), ]
  return(roc)
}

auc_mimic <- calc_auc(
  train_mimic_final$outcome_escalation_24h,
  train_mimic_final$pred_final
)

auc_eicu <- calc_auc(
  test_eicu_final$outcome_escalation_24h,
  test_eicu_final$pred_final
)

roc_mimic <- make_roc_data(
  train_mimic_final$outcome_escalation_24h,
  train_mimic_final$pred_final,
  paste0("MIMIC-IV, AUC = ", sprintf("%.3f", auc_mimic))
)

roc_eicu <- make_roc_data(
  test_eicu_final$outcome_escalation_24h,
  test_eicu_final$pred_final,
  paste0("eICU, AUC = ", sprintf("%.3f", auc_eicu))
)

roc_all <- rbind(roc_mimic, roc_eicu)


# ============================================================
# Figure 2: ROC curve
# ============================================================

fig_roc <- ggplot(roc_all, aes(x = fpr, y = sensitivity, linetype = cohort_source)) +
  geom_line(linewidth = 1.0) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.6) +
  coord_equal() +
  labs(
    x = "1 - Specificity",
    y = "Sensitivity",
    linetype = NULL,
    title = "Discrimination of the final clinical model"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = c(0.65, 0.20),
    legend.background = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

print(fig_roc)

ggsave(
  filename = file.path(fig_dir, "Figure_2_ROC_final_model.pdf"),
  plot = fig_roc,
  width = 6,
  height = 5
)

ggsave(
  filename = file.path(fig_dir, "Figure_2_ROC_final_model.png"),
  plot = fig_roc,
  width = 6,
  height = 5,
  dpi = 600
)


# ============================================================
# Figure 3: Calibration plot
# ============================================================

make_calibration_group <- function(dat, pred_col, cohort_name, group_n = 5) {
  
  cuts <- unique(
    quantile(
      dat[[pred_col]],
      probs = seq(0, 1, length.out = group_n + 1),
      na.rm = TRUE
    )
  )
  
  dat2 <- dat
  
  if (length(cuts) <= 2) {
    dat2$risk_group <- 1
  } else {
    dat2$risk_group <- cut(
      dat2[[pred_col]],
      breaks = cuts,
      include.lowest = TRUE,
      labels = FALSE
    )
  }
  
  out <- do.call(
    rbind,
    lapply(sort(unique(dat2$risk_group)), function(g) {
      sub <- dat2[dat2$risk_group == g, ]
      data.frame(
        cohort_source = cohort_name,
        risk_group = g,
        n = nrow(sub),
        observed = mean(sub$outcome_escalation_24h == 1),
        predicted = mean(sub[[pred_col]])
      )
    })
  )
  
  rownames(out) <- NULL
  return(out)
}

cal_mimic <- make_calibration_group(
  train_mimic_final,
  pred_col = "pred_final",
  cohort_name = "MIMIC-IV",
  group_n = 5
)

cal_eicu <- make_calibration_group(
  test_eicu_final,
  pred_col = "pred_final",
  cohort_name = "eICU",
  group_n = 5
)

cal_all <- rbind(cal_mimic, cal_eicu)

fig_calibration <- ggplot(
  cal_all,
  aes(x = predicted, y = observed, shape = cohort_source, linetype = cohort_source)
) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", linewidth = 0.6) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 2.8) +
  scale_x_continuous(
    limits = c(0, 0.75),
    labels = function(x) paste0(round(100 * x), "%")
  ) +
  scale_y_continuous(
    limits = c(0, 0.75),
    labels = function(x) paste0(round(100 * x), "%")
  ) +
  labs(
    x = "Mean predicted risk",
    y = "Observed event rate",
    shape = NULL,
    linetype = NULL,
    title = "Calibration of the final clinical model"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = c(0.25, 0.80),
    legend.background = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

print(fig_calibration)

ggsave(
  filename = file.path(fig_dir, "Figure_3_Calibration_final_model.pdf"),
  plot = fig_calibration,
  width = 6,
  height = 5
)

ggsave(
  filename = file.path(fig_dir, "Figure_3_Calibration_final_model.png"),
  plot = fig_calibration,
  width = 6,
  height = 5,
  dpi = 600
)


# ============================================================
# Figure 4: Risk quintiles
# ============================================================

risk_plot_data <- final_risk_group_table
risk_plot_data$risk_group <- factor(
  risk_plot_data$risk_group,
  levels = 1:5,
  labels = c("Q1", "Q2", "Q3", "Q4", "Q5")
)

fig_risk <- ggplot(
  risk_plot_data,
  aes(x = risk_group, y = observed_event_pct, group = cohort_source, linetype = cohort_source, shape = cohort_source)
) +
  geom_line(linewidth = 0.9) +
  geom_point(size = 3) +
  labs(
    x = "Predicted risk quintile",
    y = "Observed event rate (%)",
    linetype = NULL,
    shape = NULL,
    title = "Observed event rates across predicted risk quintiles"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = c(0.20, 0.80),
    legend.background = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

print(fig_risk)

ggsave(
  filename = file.path(fig_dir, "Figure_4_Risk_quintiles_final_model.pdf"),
  plot = fig_risk,
  width = 6,
  height = 5
)

ggsave(
  filename = file.path(fig_dir, "Figure_4_Risk_quintiles_final_model.png"),
  plot = fig_risk,
  width = 6,
  height = 5,
  dpi = 600
)


# ============================================================
# Figure 5: Model comparison
# ============================================================

model_compare_plot_data <- table_model_comparison
model_compare_plot_data$model_label <- factor(
  model_compare_plot_data$model,
  levels = c(
    "hemodynamic_only_5",
    "clinical_reduced_8",
    "no_spo2_14",
    "full_core_15"
  ),
  labels = c(
    "Hemodynamic only",
    "Clinical reduced",
    "No SpO2",
    "Full core"
  )
)

fig_model_compare <- ggplot(
  model_compare_plot_data,
  aes(x = model_label, y = auc, shape = cohort_source, group = cohort_source, linetype = cohort_source)
) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 3) +
  coord_flip() +
  scale_y_continuous(limits = c(0.55, 0.85)) +
  labs(
    x = NULL,
    y = "AUC",
    shape = NULL,
    linetype = NULL,
    title = "Comparison of candidate models"
  ) +
  theme_classic(base_size = 13) +
  theme(
    legend.position = c(0.25, 0.20),
    legend.background = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

print(fig_model_compare)

ggsave(
  filename = file.path(fig_dir, "Figure_5_Model_comparison.pdf"),
  plot = fig_model_compare,
  width = 6,
  height = 4.8
)

ggsave(
  filename = file.path(fig_dir, "Figure_5_Model_comparison.png"),
  plot = fig_model_compare,
  width = 6,
  height = 4.8,
  dpi = 600
)


# 6. 导出绘图用数据
write.csv(
  roc_all,
  file = file.path(fig_dir, "Figure_2_ROC_plot_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  cal_all,
  file = file.path(fig_dir, "Figure_3_Calibration_plot_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  risk_plot_data,
  file = file.path(fig_dir, "Figure_4_Risk_quintiles_plot_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  model_compare_plot_data,
  file = file.path(fig_dir, "Figure_5_Model_comparison_plot_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)


# 7. 保存绘图环境
save(
  fig_roc,
  fig_calibration,
  fig_risk,
  fig_model_compare,
  roc_all,
  cal_all,
  risk_plot_data,
  model_compare_plot_data,
  file = file.path(fig_dir, "AMI_NOAF_step11_final_figures.RData")
)

cat("\nStep 11完成：最终论文图已导出至：\n")
print(fig_dir)

cat("\n导出的图片和绘图数据：\n")
print(list.files(fig_dir))

# ============================================================
# Step 12: Generate baseline characteristics tables
# ============================================================

# 1. 读取清洗后的原始数据
if (!exists("model_core_v1")) {
  load("AMI_NOAF_step3_clean_define_vars.RData")
}

# 2. 创建输出文件夹
result_dir <- file.path(data_dir, "final_results")

if (!dir.exists(result_dir)) {
  dir.create(result_dir, recursive = TRUE)
}

# 3. 定义用于基线表的变量
table1_vars <- c(
  "age",
  "male",
  "hours_from_icu_to_noaf",
  "hr_mean_pre6",
  "hr_max_pre6",
  "map_min_pre6",
  "rr_mean_pre6",
  "spo2_min_pre6",
  "bicarbonate_min_pre24",
  "creatinine_max_pre24",
  "bun_max_pre24",
  "potassium_max_pre24",
  "wbc_max_pre24",
  "hemoglobin_min_pre24",
  "platelet_min_pre24",
  "vaso_agent_count_pre6"
)

# 4. 变量标签
table1_labels <- data.frame(
  variable = c(
    "age",
    "male",
    "hours_from_icu_to_noaf",
    "hr_mean_pre6",
    "hr_max_pre6",
    "map_min_pre6",
    "rr_mean_pre6",
    "spo2_min_pre6",
    "bicarbonate_min_pre24",
    "creatinine_max_pre24",
    "bun_max_pre24",
    "potassium_max_pre24",
    "wbc_max_pre24",
    "hemoglobin_min_pre24",
    "platelet_min_pre24",
    "vaso_agent_count_pre6"
  ),
  label = c(
    "Age, years",
    "Male sex",
    "Time from ICU admission to NOAF/AFL, hours",
    "Mean heart rate within 6 h before NOAF/AFL, beats/min",
    "Maximum heart rate within 6 h before NOAF/AFL, beats/min",
    "Minimum MAP within 6 h before NOAF/AFL, mmHg",
    "Mean respiratory rate within 6 h before NOAF/AFL, breaths/min",
    "Minimum SpO2 within 6 h before NOAF/AFL, %",
    "Minimum bicarbonate within 24 h before NOAF/AFL, mmol/L",
    "Maximum creatinine within 24 h before NOAF/AFL, mg/dL",
    "Maximum blood urea nitrogen within 24 h before NOAF/AFL, mg/dL",
    "Maximum potassium within 24 h before NOAF/AFL, mmol/L",
    "Maximum white blood cell count within 24 h before NOAF/AFL, 10^9/L",
    "Minimum hemoglobin within 24 h before NOAF/AFL, g/dL",
    "Minimum platelet count within 24 h before NOAF/AFL, 10^9/L",
    "Number of vasoactive/inotropic agents within 6 h before NOAF/AFL"
  ),
  type = c(
    "continuous",
    "binary",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous"
  ),
  stringsAsFactors = FALSE
)

# 5. 格式化函数
format_continuous <- function(x) {
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  med <- median(x)
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  
  paste0(
    round(med, 2),
    " (",
    round(q1, 2),
    "-",
    round(q3, 2),
    ")"
  )
}

format_binary <- function(x) {
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  n1 <- sum(x == 1)
  pct <- 100 * n1 / length(x)
  
  paste0(
    n1,
    " (",
    round(pct, 1),
    "%)"
  )
}

# 6. P值函数
get_p_value <- function(x, group, type) {
  ok <- !is.na(x) & !is.na(group)
  x <- x[ok]
  group <- group[ok]
  
  if (length(unique(group)) < 2) {
    return(NA_real_)
  }
  
  p <- tryCatch({
    if (type == "continuous") {
      wilcox.test(x ~ group)$p.value
    } else {
      tab <- table(x, group)
      if (any(tab < 5)) {
        fisher.test(tab)$p.value
      } else {
        chisq.test(tab)$p.value
      }
    }
  }, error = function(e) NA_real_)
  
  return(p)
}

format_p <- function(p) {
  if (is.na(p)) {
    return(NA_character_)
  }
  if (p < 0.001) {
    return("<0.001")
  }
  return(sprintf("%.3f", p))
}

# 7. 生成总体队列特征表：MIMIC-IV vs eICU
make_cohort_characteristics_table <- function(dat, vars, label_df) {
  
  out <- data.frame()
  
  # 先添加样本量和事件数
  cohort_levels <- c("MIMIC-IV", "eICU")
  
  n_row <- data.frame(
    variable = "N",
    label = "Number of patients",
    MIMIC_IV = as.character(sum(dat$cohort_source == "MIMIC-IV")),
    eICU = as.character(sum(dat$cohort_source == "eICU")),
    p_value = NA_character_,
    stringsAsFactors = FALSE
  )
  
  event_row <- data.frame(
    variable = "outcome_escalation_24h",
    label = "Circulatory treatment escalation within 24 h, n (%)",
    MIMIC_IV = format_binary(dat$outcome_escalation_24h[dat$cohort_source == "MIMIC-IV"]),
    eICU = format_binary(dat$outcome_escalation_24h[dat$cohort_source == "eICU"]),
    p_value = format_p(
      get_p_value(
        dat$outcome_escalation_24h,
        dat$cohort_source,
        "binary"
      )
    ),
    stringsAsFactors = FALSE
  )
  
  out <- rbind(out, n_row, event_row)
  
  for (v in vars) {
    lab <- label_df$label[label_df$variable == v]
    typ <- label_df$type[label_df$variable == v]
    
    x_mimic <- dat[dat$cohort_source == "MIMIC-IV", v]
    x_eicu <- dat[dat$cohort_source == "eICU", v]
    
    val_mimic <- if (typ == "continuous") {
      format_continuous(x_mimic)
    } else {
      format_binary(x_mimic)
    }
    
    val_eicu <- if (typ == "continuous") {
      format_continuous(x_eicu)
    } else {
      format_binary(x_eicu)
    }
    
    p <- get_p_value(dat[[v]], dat$cohort_source, typ)
    
    out <- rbind(
      out,
      data.frame(
        variable = v,
        label = lab,
        MIMIC_IV = val_mimic,
        eICU = val_eicu,
        p_value = format_p(p),
        stringsAsFactors = FALSE
      )
    )
  }
  
  return(out)
}

table1_cohort_characteristics <- make_cohort_characteristics_table(
  model_core_v1,
  table1_vars,
  table1_labels
)

cat("\nTable 1: Cohort characteristics\n")
print(table1_cohort_characteristics)


# 8. 生成按结局分层的特征表
make_outcome_characteristics_table <- function(dat, vars, label_df) {
  
  out <- data.frame()
  
  for (coh in c("MIMIC-IV", "eICU")) {
    
    subdat <- dat[dat$cohort_source == coh, ]
    
    n_no <- sum(subdat$outcome_escalation_24h == 0)
    n_yes <- sum(subdat$outcome_escalation_24h == 1)
    
    out <- rbind(
      out,
      data.frame(
        cohort_source = coh,
        variable = "N",
        label = "Number of patients",
        no_escalation = as.character(n_no),
        escalation = as.character(n_yes),
        p_value = NA_character_,
        stringsAsFactors = FALSE
      )
    )
    
    for (v in vars) {
      lab <- label_df$label[label_df$variable == v]
      typ <- label_df$type[label_df$variable == v]
      
      x_no <- subdat[subdat$outcome_escalation_24h == 0, v]
      x_yes <- subdat[subdat$outcome_escalation_24h == 1, v]
      
      val_no <- if (typ == "continuous") {
        format_continuous(x_no)
      } else {
        format_binary(x_no)
      }
      
      val_yes <- if (typ == "continuous") {
        format_continuous(x_yes)
      } else {
        format_binary(x_yes)
      }
      
      p <- get_p_value(
        subdat[[v]],
        subdat$outcome_escalation_24h,
        typ
      )
      
      out <- rbind(
        out,
        data.frame(
          cohort_source = coh,
          variable = v,
          label = lab,
          no_escalation = val_no,
          escalation = val_yes,
          p_value = format_p(p),
          stringsAsFactors = FALSE
        )
      )
    }
  }
  
  return(out)
}

table_s1_characteristics_by_outcome <- make_outcome_characteristics_table(
  model_core_v1,
  table1_vars,
  table1_labels
)

cat("\nTable S1: Characteristics by outcome\n")
print(table_s1_characteristics_by_outcome)


# 9. 缺失值表
make_missingness_table <- function(dat, vars, label_df) {
  
  out <- data.frame()
  
  for (v in vars) {
    lab <- label_df$label[label_df$variable == v]
    
    for (coh in c("MIMIC-IV", "eICU")) {
      x <- dat[dat$cohort_source == coh, v]
      
      out <- rbind(
        out,
        data.frame(
          cohort_source = coh,
          variable = v,
          label = lab,
          n = length(x),
          missing_n = sum(is.na(x)),
          missing_pct = round(100 * mean(is.na(x)), 2),
          stringsAsFactors = FALSE
        )
      )
    }
  }
  
  return(out)
}

table_missingness_core_variables <- make_missingness_table(
  model_core_v1,
  table1_vars,
  table1_labels
)

cat("\nMissingness table\n")
print(table_missingness_core_variables)


# 10. 导出CSV
write.csv(
  table1_cohort_characteristics,
  file = file.path(result_dir, "Table_1_cohort_characteristics.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_s1_characteristics_by_outcome,
  file = file.path(result_dir, "Table_S1_characteristics_by_outcome.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_missingness_core_variables,
  file = file.path(result_dir, "Table_S2_missingness_core_variables.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 11. 保存RData
save(
  table1_cohort_characteristics,
  table_s1_characteristics_by_outcome,
  table_missingness_core_variables,
  table1_vars,
  table1_labels,
  file = file.path(result_dir, "AMI_NOAF_step12_baseline_tables.RData")
)

cat("\nStep 12完成：基线特征表已导出至：\n")
print(result_dir)

cat("\n当前final_results文件夹中的文件：\n")
print(list.files(result_dir))

# ============================================================
# Step 12b: Fix baseline tables by removing hr_max_pre6
# ============================================================

# 1. 确保已经有 Step 12 的对象
if (!exists("model_core_v1")) {
  load("AMI_NOAF_step3_clean_define_vars.RData")
}

result_dir <- file.path(data_dir, "final_results")

if (!dir.exists(result_dir)) {
  dir.create(result_dir, recursive = TRUE)
}

# 2. 删除 hr_max_pre6 后的变量
table1_vars_fix <- c(
  "age",
  "male",
  "hours_from_icu_to_noaf",
  "hr_mean_pre6",
  "map_min_pre6",
  "rr_mean_pre6",
  "spo2_min_pre6",
  "bicarbonate_min_pre24",
  "creatinine_max_pre24",
  "bun_max_pre24",
  "potassium_max_pre24",
  "wbc_max_pre24",
  "hemoglobin_min_pre24",
  "platelet_min_pre24",
  "vaso_agent_count_pre6"
)

table1_labels_fix <- data.frame(
  variable = c(
    "age",
    "male",
    "hours_from_icu_to_noaf",
    "hr_mean_pre6",
    "map_min_pre6",
    "rr_mean_pre6",
    "spo2_min_pre6",
    "bicarbonate_min_pre24",
    "creatinine_max_pre24",
    "bun_max_pre24",
    "potassium_max_pre24",
    "wbc_max_pre24",
    "hemoglobin_min_pre24",
    "platelet_min_pre24",
    "vaso_agent_count_pre6"
  ),
  label = c(
    "Age, years",
    "Male sex",
    "Time from ICU admission to NOAF/AFL, hours",
    "Mean heart rate within 6 h before NOAF/AFL, beats/min",
    "Minimum MAP within 6 h before NOAF/AFL, mmHg",
    "Mean respiratory rate within 6 h before NOAF/AFL, breaths/min",
    "Minimum SpO2 within 6 h before NOAF/AFL, %",
    "Minimum bicarbonate within 24 h before NOAF/AFL, mmol/L",
    "Maximum creatinine within 24 h before NOAF/AFL, mg/dL",
    "Maximum blood urea nitrogen within 24 h before NOAF/AFL, mg/dL",
    "Maximum potassium within 24 h before NOAF/AFL, mmol/L",
    "Maximum white blood cell count within 24 h before NOAF/AFL, 10^9/L",
    "Minimum hemoglobin within 24 h before NOAF/AFL, g/dL",
    "Minimum platelet count within 24 h before NOAF/AFL, 10^9/L",
    "Number of vasoactive/inotropic agents within 6 h before NOAF/AFL"
  ),
  type = c(
    "continuous",
    "binary",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous",
    "continuous"
  ),
  stringsAsFactors = FALSE
)

# 3. 格式化函数
format_continuous <- function(x) {
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  med <- median(x)
  q1 <- quantile(x, 0.25)
  q3 <- quantile(x, 0.75)
  
  paste0(
    round(med, 2),
    " (",
    round(q1, 2),
    "-",
    round(q3, 2),
    ")"
  )
}

format_binary <- function(x) {
  x <- x[!is.na(x)]
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  n1 <- sum(x == 1)
  pct <- 100 * n1 / length(x)
  
  paste0(
    n1,
    " (",
    round(pct, 1),
    "%)"
  )
}

get_p_value <- function(x, group, type) {
  ok <- !is.na(x) & !is.na(group)
  x <- x[ok]
  group <- group[ok]
  
  if (length(unique(group)) < 2) {
    return(NA_real_)
  }
  
  p <- tryCatch({
    if (type == "continuous") {
      wilcox.test(x ~ group)$p.value
    } else {
      tab <- table(x, group)
      if (any(tab < 5)) {
        fisher.test(tab)$p.value
      } else {
        chisq.test(tab)$p.value
      }
    }
  }, error = function(e) NA_real_)
  
  return(p)
}

format_p <- function(p) {
  if (is.na(p)) {
    return(NA_character_)
  }
  if (p < 0.001) {
    return("<0.001")
  }
  return(sprintf("%.3f", p))
}

# 4. 生成总体队列表
make_cohort_characteristics_table <- function(dat, vars, label_df) {
  
  out <- data.frame()
  
  n_row <- data.frame(
    variable = "N",
    label = "Number of patients",
    MIMIC_IV = as.character(sum(dat$cohort_source == "MIMIC-IV")),
    eICU = as.character(sum(dat$cohort_source == "eICU")),
    p_value = NA_character_,
    stringsAsFactors = FALSE
  )
  
  event_row <- data.frame(
    variable = "outcome_escalation_24h",
    label = "Circulatory treatment escalation within 24 h, n (%)",
    MIMIC_IV = format_binary(dat$outcome_escalation_24h[dat$cohort_source == "MIMIC-IV"]),
    eICU = format_binary(dat$outcome_escalation_24h[dat$cohort_source == "eICU"]),
    p_value = format_p(
      get_p_value(
        dat$outcome_escalation_24h,
        dat$cohort_source,
        "binary"
      )
    ),
    stringsAsFactors = FALSE
  )
  
  out <- rbind(out, n_row, event_row)
  
  for (v in vars) {
    lab <- label_df$label[label_df$variable == v]
    typ <- label_df$type[label_df$variable == v]
    
    x_mimic <- dat[dat$cohort_source == "MIMIC-IV", v]
    x_eicu <- dat[dat$cohort_source == "eICU", v]
    
    val_mimic <- if (typ == "continuous") {
      format_continuous(x_mimic)
    } else {
      format_binary(x_mimic)
    }
    
    val_eicu <- if (typ == "continuous") {
      format_continuous(x_eicu)
    } else {
      format_binary(x_eicu)
    }
    
    p <- get_p_value(dat[[v]], dat$cohort_source, typ)
    
    out <- rbind(
      out,
      data.frame(
        variable = v,
        label = lab,
        MIMIC_IV = val_mimic,
        eICU = val_eicu,
        p_value = format_p(p),
        stringsAsFactors = FALSE
      )
    )
  }
  
  return(out)
}

table1_cohort_characteristics_fix <- make_cohort_characteristics_table(
  model_core_v1,
  table1_vars_fix,
  table1_labels_fix
)

# 5. 生成按结局分层表
make_outcome_characteristics_table <- function(dat, vars, label_df) {
  
  out <- data.frame()
  
  for (coh in c("MIMIC-IV", "eICU")) {
    
    subdat <- dat[dat$cohort_source == coh, ]
    
    n_no <- sum(subdat$outcome_escalation_24h == 0)
    n_yes <- sum(subdat$outcome_escalation_24h == 1)
    
    out <- rbind(
      out,
      data.frame(
        cohort_source = coh,
        variable = "N",
        label = "Number of patients",
        no_escalation = as.character(n_no),
        escalation = as.character(n_yes),
        p_value = NA_character_,
        stringsAsFactors = FALSE
      )
    )
    
    for (v in vars) {
      lab <- label_df$label[label_df$variable == v]
      typ <- label_df$type[label_df$variable == v]
      
      x_no <- subdat[subdat$outcome_escalation_24h == 0, v]
      x_yes <- subdat[subdat$outcome_escalation_24h == 1, v]
      
      val_no <- if (typ == "continuous") {
        format_continuous(x_no)
      } else {
        format_binary(x_no)
      }
      
      val_yes <- if (typ == "continuous") {
        format_continuous(x_yes)
      } else {
        format_binary(x_yes)
      }
      
      p <- get_p_value(
        subdat[[v]],
        subdat$outcome_escalation_24h,
        typ
      )
      
      out <- rbind(
        out,
        data.frame(
          cohort_source = coh,
          variable = v,
          label = lab,
          no_escalation = val_no,
          escalation = val_yes,
          p_value = format_p(p),
          stringsAsFactors = FALSE
        )
      )
    }
  }
  
  return(out)
}

table_s1_characteristics_by_outcome_fix <- make_outcome_characteristics_table(
  model_core_v1,
  table1_vars_fix,
  table1_labels_fix
)

# 6. 缺失值表
make_missingness_table <- function(dat, vars, label_df) {
  
  out <- data.frame()
  
  for (v in vars) {
    lab <- label_df$label[label_df$variable == v]
    
    for (coh in c("MIMIC-IV", "eICU")) {
      x <- dat[dat$cohort_source == coh, v]
      
      out <- rbind(
        out,
        data.frame(
          cohort_source = coh,
          variable = v,
          label = lab,
          n = length(x),
          missing_n = sum(is.na(x)),
          missing_pct = round(100 * mean(is.na(x)), 2),
          stringsAsFactors = FALSE
        )
      )
    }
  }
  
  return(out)
}

table_missingness_core_variables_fix <- make_missingness_table(
  model_core_v1,
  table1_vars_fix,
  table1_labels_fix
)

# 7. 导出修正版
write.csv(
  table1_cohort_characteristics_fix,
  file = file.path(result_dir, "Table_1_cohort_characteristics_fixed.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_s1_characteristics_by_outcome_fix,
  file = file.path(result_dir, "Table_S1_characteristics_by_outcome_fixed.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  table_missingness_core_variables_fix,
  file = file.path(result_dir, "Table_S2_missingness_core_variables_fixed.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

save(
  table1_cohort_characteristics_fix,
  table_s1_characteristics_by_outcome_fix,
  table_missingness_core_variables_fix,
  table1_vars_fix,
  table1_labels_fix,
  file = file.path(result_dir, "AMI_NOAF_step12b_baseline_tables_fixed.RData")
)

cat("\nStep 12b完成：修正版基线表已导出。\n")
print(list.files(result_dir))

# ============================================================
# Step 13: Decision curve analysis and threshold performance
# ============================================================

# 1. 读取最终模型结果
if (!exists("final_fit") || !exists("train_mimic_final") || !exists("test_eicu_final")) {
  load("AMI_NOAF_step9_final_clinical_reduced_model.RData")
}

result_dir <- file.path(data_dir, "final_results")
fig_dir <- file.path(data_dir, "final_results", "figures")

if (!dir.exists(result_dir)) {
  dir.create(result_dir, recursive = TRUE)
}

if (!dir.exists(fig_dir)) {
  dir.create(fig_dir, recursive = TRUE)
}

# 2. 加载ggplot2
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)

# 3. 确保预测概率存在
if (!"pred_final" %in% names(train_mimic_final)) {
  train_mimic_final$pred_final <- predict(
    final_fit,
    newdata = train_mimic_final,
    type = "response"
  )
}

if (!"pred_final" %in% names(test_eicu_final)) {
  test_eicu_final$pred_final <- predict(
    final_fit,
    newdata = test_eicu_final,
    type = "response"
  )
}

# 4. 如果eICU截距更新预测不存在，则重新计算
logit_safe <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  log(p / (1 - p))
}

expit <- function(x) {
  1 / (1 + exp(-x))
}

if (!"pred_final_intercept_updated" %in% names(test_eicu_final)) {
  eicu_lp_final <- logit_safe(test_eicu_final$pred_final)
  
  fit_eicu_final_intercept_update <- glm(
    outcome_escalation_24h ~ offset(eicu_lp_final),
    data = test_eicu_final,
    family = binomial()
  )
  
  eicu_final_calibration_intercept <- as.numeric(
    coef(fit_eicu_final_intercept_update)[1]
  )
  
  test_eicu_final$pred_final_intercept_updated <- expit(
    eicu_final_calibration_intercept + eicu_lp_final
  )
}

# 5. 定义阈值表现函数
threshold_performance_one <- function(dat, pred_col, cohort_name, model_name, thresholds) {
  
  y <- dat$outcome_escalation_24h
  pred <- dat[[pred_col]]
  
  out <- do.call(
    rbind,
    lapply(thresholds, function(th) {
      
      high_risk <- ifelse(pred >= th, 1, 0)
      
      tp <- sum(high_risk == 1 & y == 1, na.rm = TRUE)
      fp <- sum(high_risk == 1 & y == 0, na.rm = TRUE)
      tn <- sum(high_risk == 0 & y == 0, na.rm = TRUE)
      fn <- sum(high_risk == 0 & y == 1, na.rm = TRUE)
      
      sensitivity <- ifelse((tp + fn) == 0, NA, tp / (tp + fn))
      specificity <- ifelse((tn + fp) == 0, NA, tn / (tn + fp))
      ppv <- ifelse((tp + fp) == 0, NA, tp / (tp + fp))
      npv <- ifelse((tn + fn) == 0, NA, tn / (tn + fn))
      accuracy <- (tp + tn) / length(y)
      f1 <- ifelse(
        is.na(ppv) | is.na(sensitivity) | (ppv + sensitivity) == 0,
        NA,
        2 * ppv * sensitivity / (ppv + sensitivity)
      )
      
      data.frame(
        cohort_source = cohort_name,
        model = model_name,
        threshold = th,
        n = length(y),
        event_n = sum(y == 1, na.rm = TRUE),
        high_risk_n = sum(high_risk == 1, na.rm = TRUE),
        high_risk_pct = 100 * mean(high_risk == 1, na.rm = TRUE),
        tp = tp,
        fp = fp,
        tn = tn,
        fn = fn,
        sensitivity = sensitivity,
        specificity = specificity,
        ppv = ppv,
        npv = npv,
        accuracy = accuracy,
        f1 = f1
      )
    })
  )
  
  return(out)
}

thresholds_main <- c(0.10, 0.20, 0.30, 0.40, 0.50, 0.60)

threshold_performance_final <- rbind(
  threshold_performance_one(
    train_mimic_final,
    pred_col = "pred_final",
    cohort_name = "MIMIC-IV",
    model_name = "final_original",
    thresholds = thresholds_main
  ),
  threshold_performance_one(
    test_eicu_final,
    pred_col = "pred_final",
    cohort_name = "eICU",
    model_name = "final_original",
    thresholds = thresholds_main
  ),
  threshold_performance_one(
    test_eicu_final,
    pred_col = "pred_final_intercept_updated",
    cohort_name = "eICU",
    model_name = "final_intercept_updated",
    thresholds = thresholds_main
  )
)

# 数字美化
threshold_performance_final_print <- threshold_performance_final
num_round_cols <- c(
  "threshold",
  "high_risk_pct",
  "sensitivity",
  "specificity",
  "ppv",
  "npv",
  "accuracy",
  "f1"
)

threshold_performance_final_print[num_round_cols] <- lapply(
  threshold_performance_final_print[num_round_cols],
  function(x) round(x, 3)
)

cat("\nThreshold performance table:\n")
print(threshold_performance_final_print)

# 6. 决策曲线分析函数
decision_curve_one <- function(dat, pred_col, cohort_name, model_name, thresholds) {
  
  y <- dat$outcome_escalation_24h
  pred <- dat[[pred_col]]
  n <- length(y)
  event_rate <- mean(y == 1, na.rm = TRUE)
  
  out <- do.call(
    rbind,
    lapply(thresholds, function(pt) {
      
      high_risk <- ifelse(pred >= pt, 1, 0)
      
      tp <- sum(high_risk == 1 & y == 1, na.rm = TRUE)
      fp <- sum(high_risk == 1 & y == 0, na.rm = TRUE)
      
      net_benefit_model <- (tp / n) - (fp / n) * (pt / (1 - pt))
      net_benefit_all <- event_rate - (1 - event_rate) * (pt / (1 - pt))
      net_benefit_none <- 0
      
      data.frame(
        cohort_source = cohort_name,
        model = model_name,
        threshold = pt,
        net_benefit = net_benefit_model,
        net_benefit_all = net_benefit_all,
        net_benefit_none = net_benefit_none,
        event_rate = event_rate
      )
    })
  )
  
  return(out)
}

dca_thresholds <- seq(0.05, 0.80, by = 0.01)

dca_mimic <- decision_curve_one(
  train_mimic_final,
  pred_col = "pred_final",
  cohort_name = "MIMIC-IV",
  model_name = "Final model",
  thresholds = dca_thresholds
)

dca_eicu_original <- decision_curve_one(
  test_eicu_final,
  pred_col = "pred_final",
  cohort_name = "eICU",
  model_name = "Final model",
  thresholds = dca_thresholds
)

dca_eicu_intercept_updated <- decision_curve_one(
  test_eicu_final,
  pred_col = "pred_final_intercept_updated",
  cohort_name = "eICU",
  model_name = "Final model, intercept updated",
  thresholds = dca_thresholds
)

dca_all <- rbind(
  dca_mimic,
  dca_eicu_original,
  dca_eicu_intercept_updated
)

# 7. 整理DCA绘图数据
dca_plot_model <- dca_all[
  dca_all$model %in% c("Final model", "Final model, intercept updated"),
]

dca_plot_model$curve <- paste(
  dca_plot_model$cohort_source,
  dca_plot_model$model,
  sep = ": "
)

# 只给 MIMIC-IV 和 eICU 各自添加 treat-all/treat-none 参考线
dca_reference <- rbind(
  data.frame(
    cohort_source = "MIMIC-IV",
    curve = "MIMIC-IV: Treat all",
    threshold = dca_mimic$threshold,
    net_benefit = dca_mimic$net_benefit_all
  ),
  data.frame(
    cohort_source = "eICU",
    curve = "eICU: Treat all",
    threshold = dca_eicu_original$threshold,
    net_benefit = dca_eicu_original$net_benefit_all
  ),
  data.frame(
    cohort_source = "Reference",
    curve = "Treat none",
    threshold = dca_mimic$threshold,
    net_benefit = 0
  )
)

dca_plot_data <- rbind(
  dca_plot_model[, c("cohort_source", "curve", "threshold", "net_benefit")],
  dca_reference[, c("cohort_source", "curve", "threshold", "net_benefit")]
)

# 8. DCA图
fig_dca <- ggplot(
  dca_plot_data,
  aes(x = threshold, y = net_benefit, linetype = curve)
) +
  geom_line(linewidth = 0.8) +
  scale_x_continuous(
    limits = c(0.05, 0.80),
    labels = function(x) paste0(round(100 * x), "%")
  ) +
  labs(
    x = "Risk threshold",
    y = "Net benefit",
    linetype = NULL,
    title = "Decision curve analysis of the final clinical model"
  ) +
  theme_classic(base_size = 12) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

print(fig_dca)

ggsave(
  filename = file.path(fig_dir, "Figure_6_Decision_curve_final_model.pdf"),
  plot = fig_dca,
  width = 7,
  height = 5
)

ggsave(
  filename = file.path(fig_dir, "Figure_6_Decision_curve_final_model.png"),
  plot = fig_dca,
  width = 7,
  height = 5,
  dpi = 600
)

# 9. 提取几个重点阈值的DCA结果
dca_key_thresholds <- dca_all[
  dca_all$threshold %in% thresholds_main,
]

dca_key_thresholds_print <- dca_key_thresholds
dca_key_thresholds_print[, c(
  "threshold",
  "net_benefit",
  "net_benefit_all",
  "net_benefit_none",
  "event_rate"
)] <- round(
  dca_key_thresholds_print[, c(
    "threshold",
    "net_benefit",
    "net_benefit_all",
    "net_benefit_none",
    "event_rate"
  )],
  4
)

cat("\nDCA key thresholds:\n")
print(dca_key_thresholds_print)

# 10. 导出结果
write.csv(
  threshold_performance_final,
  file = file.path(result_dir, "Table_S3_threshold_performance.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  dca_all,
  file = file.path(result_dir, "Table_S4_decision_curve_net_benefit.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  dca_plot_data,
  file = file.path(fig_dir, "Figure_6_Decision_curve_plot_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

save(
  threshold_performance_final,
  threshold_performance_final_print,
  dca_all,
  dca_key_thresholds,
  dca_key_thresholds_print,
  dca_plot_data,
  fig_dca,
  file = file.path(result_dir, "AMI_NOAF_step13_dca_threshold_analysis.RData")
)

cat("\nStep 13完成：DCA和阈值分析已导出。\n")

cat("\nfinal_results文件夹：\n")
print(list.files(result_dir))

cat("\nfigures文件夹：\n")
print(list.files(fig_dir))

# ============================================================
# Step 14: Export final reproducibility package
# ============================================================

# 1. 读取必要对象
if (!exists("final_fit") || !exists("train_mimic_final") || !exists("test_eicu_final")) {
  load("AMI_NOAF_step9_final_clinical_reduced_model.RData")
}

if (!exists("model_core_v1") || !exists("core_model_vars_v1")) {
  load("AMI_NOAF_step3_clean_define_vars.RData")
}

if (!exists("impute_values_v1") || !exists("scaling_params_v1")) {
  load("AMI_NOAF_step4_impute_transform_standardize.RData")
}

result_dir <- file.path(data_dir, "final_results")
fig_dir <- file.path(data_dir, "final_results", "figures")

if (!dir.exists(result_dir)) {
  dir.create(result_dir, recursive = TRUE)
}

if (!dir.exists(fig_dir)) {
  dir.create(fig_dir, recursive = TRUE)
}

# 2. 最终模型需要的原始变量
final_raw_vars <- c(
  "age",
  "male",
  "hr_mean_pre6",
  "map_min_pre6",
  "bicarbonate_min_pre24",
  "wbc_max_pre24",
  "platelet_min_pre24",
  "vaso_agent_count_pre6"
)

# 3. 最终模型变量转换说明
final_transformation_table <- data.frame(
  raw_variable = c(
    "age",
    "male",
    "hr_mean_pre6",
    "map_min_pre6",
    "bicarbonate_min_pre24",
    "wbc_max_pre24",
    "platelet_min_pre24",
    "vaso_agent_count_pre6"
  ),
  model_term = c(
    "age_z",
    "male",
    "hr_mean_pre6_z",
    "map_min_pre6_z",
    "bicarbonate_min_pre24_z",
    "log1p_wbc_max_pre24_z",
    "log1p_platelet_min_pre24_z",
    "vaso_agent_count_pre6_z"
  ),
  transformation = c(
    "standardize",
    "none",
    "standardize",
    "standardize",
    "standardize",
    "log1p then standardize",
    "log1p then standardize",
    "standardize"
  ),
  description = c(
    "Age in years",
    "Male sex, coded as 1 for male and 0 for female",
    "Mean heart rate within 6 h before NOAF/AFL onset",
    "Minimum MAP within 6 h before NOAF/AFL onset",
    "Minimum bicarbonate within 24 h before NOAF/AFL onset",
    "Maximum WBC within 24 h before NOAF/AFL onset",
    "Minimum platelet count within 24 h before NOAF/AFL onset",
    "Number of vasoactive/inotropic agents within 6 h before NOAF/AFL onset"
  ),
  stringsAsFactors = FALSE
)

# 4. 最终模型缺失值填补参数
final_imputation_values <- data.frame(
  variable = final_raw_vars,
  impute_value = as.numeric(impute_values_v1[final_raw_vars]),
  source = "Median value from the MIMIC-IV training cohort",
  stringsAsFactors = FALSE
)

# 5. 最终模型标准化参数
final_scaling_variables <- c(
  "age",
  "hr_mean_pre6",
  "map_min_pre6",
  "bicarbonate_min_pre24",
  "log1p_wbc_max_pre24",
  "log1p_platelet_min_pre24",
  "vaso_agent_count_pre6"
)

final_scaling_parameters <- scaling_params_v1[
  scaling_params_v1$variable %in% final_scaling_variables,
]

final_scaling_parameters <- final_scaling_parameters[
  match(final_scaling_variables, final_scaling_parameters$variable),
]

rownames(final_scaling_parameters) <- NULL

# 6. 最终模型系数
final_coefficients <- coef(final_fit)

final_coefficients_for_implementation <- data.frame(
  term = names(final_coefficients),
  coefficient = as.numeric(final_coefficients),
  stringsAsFactors = FALSE
)

final_coefficients_for_implementation$coefficient <- round(
  final_coefficients_for_implementation$coefficient,
  10
)

# 7. 写出预测函数到R脚本
predict_function_text <- c(
  "# ============================================================",
  "# Final clinical prediction model for circulatory treatment escalation",
  "# after NOAF/AFL onset in ICU patients with AMI",
  "# ============================================================",
  "",
  "predict_ami_noaf_escalation <- function(newdata) {",
  "  ",
  "  required_vars <- c(",
  paste0("    \"", final_raw_vars, "\"", collapse = ",\n"),
  "  )",
  "  ",
  "  missing_vars <- setdiff(required_vars, names(newdata))",
  "  if (length(missing_vars) > 0) {",
  "    stop(\"Missing required variables: \", paste(missing_vars, collapse = \", \"))",
  "  }",
  "  ",
  "  dat <- newdata",
  "  ",
  "  # Imputation values from the MIMIC-IV training cohort",
  paste0(
    "  impute_values <- c(",
    paste(
      paste0(names(impute_values_v1[final_raw_vars]), " = ", as.numeric(impute_values_v1[final_raw_vars])),
      collapse = ", "
    ),
    ")"
  ),
  "  ",
  "  for (v in required_vars) {",
  "    dat[[v]] <- suppressWarnings(as.numeric(dat[[v]]))",
  "    dat[[v]][is.na(dat[[v]])] <- impute_values[[v]]",
  "  }",
  "  ",
  "  # Transform variables",
  "  dat$log1p_wbc_max_pre24 <- log1p(dat$wbc_max_pre24)",
  "  dat$log1p_platelet_min_pre24 <- log1p(dat$platelet_min_pre24)",
  "  ",
  "  # Standardization parameters from the MIMIC-IV training cohort",
  paste0(
    "  scaling_mean <- c(",
    paste(
      paste0(final_scaling_parameters$variable, " = ", final_scaling_parameters$mean),
      collapse = ", "
    ),
    ")"
  ),
  paste0(
    "  scaling_sd <- c(",
    paste(
      paste0(final_scaling_parameters$variable, " = ", final_scaling_parameters$sd),
      collapse = ", "
    ),
    ")"
  ),
  "  ",
  "  dat$age_z <- (dat$age - scaling_mean[['age']]) / scaling_sd[['age']]",
  "  dat$hr_mean_pre6_z <- (dat$hr_mean_pre6 - scaling_mean[['hr_mean_pre6']]) / scaling_sd[['hr_mean_pre6']]",
  "  dat$map_min_pre6_z <- (dat$map_min_pre6 - scaling_mean[['map_min_pre6']]) / scaling_sd[['map_min_pre6']]",
  "  dat$bicarbonate_min_pre24_z <- (dat$bicarbonate_min_pre24 - scaling_mean[['bicarbonate_min_pre24']]) / scaling_sd[['bicarbonate_min_pre24']]",
  "  dat$log1p_wbc_max_pre24_z <- (dat$log1p_wbc_max_pre24 - scaling_mean[['log1p_wbc_max_pre24']]) / scaling_sd[['log1p_wbc_max_pre24']]",
  "  dat$log1p_platelet_min_pre24_z <- (dat$log1p_platelet_min_pre24 - scaling_mean[['log1p_platelet_min_pre24']]) / scaling_sd[['log1p_platelet_min_pre24']]",
  "  dat$vaso_agent_count_pre6_z <- (dat$vaso_agent_count_pre6 - scaling_mean[['vaso_agent_count_pre6']]) / scaling_sd[['vaso_agent_count_pre6']]",
  "  ",
  "  # Model coefficients",
  paste0(
    "  coef <- c(",
    paste(
      paste0("`", names(final_coefficients), "` = ", as.numeric(final_coefficients)),
      collapse = ", "
    ),
    ")"
  ),
  "  ",
  "  lp <- coef[['(Intercept)']] +",
  "    coef[['age_z']] * dat$age_z +",
  "    coef[['male']] * dat$male +",
  "    coef[['hr_mean_pre6_z']] * dat$hr_mean_pre6_z +",
  "    coef[['map_min_pre6_z']] * dat$map_min_pre6_z +",
  "    coef[['bicarbonate_min_pre24_z']] * dat$bicarbonate_min_pre24_z +",
  "    coef[['log1p_wbc_max_pre24_z']] * dat$log1p_wbc_max_pre24_z +",
  "    coef[['log1p_platelet_min_pre24_z']] * dat$log1p_platelet_min_pre24_z +",
  "    coef[['vaso_agent_count_pre6_z']] * dat$vaso_agent_count_pre6_z",
  "  ",
  "  predicted_risk <- 1 / (1 + exp(-lp))",
  "  ",
  "  out <- data.frame(",
  "    predicted_risk = predicted_risk",
  "  )",
  "  ",
  "  return(out)",
  "}",
  ""
)

writeLines(
  predict_function_text,
  con = file.path(result_dir, "Final_model_predict_function.R"),
  useBytes = TRUE
)

# 8. 在当前环境中定义同样的预测函数，用于自检
predict_ami_noaf_escalation <- function(newdata) {
  
  required_vars <- final_raw_vars
  
  missing_vars <- setdiff(required_vars, names(newdata))
  if (length(missing_vars) > 0) {
    stop("Missing required variables: ", paste(missing_vars, collapse = ", "))
  }
  
  dat <- newdata
  
  impute_values <- as.numeric(impute_values_v1[final_raw_vars])
  names(impute_values) <- final_raw_vars
  
  for (v in required_vars) {
    dat[[v]] <- suppressWarnings(as.numeric(dat[[v]]))
    dat[[v]][is.na(dat[[v]])] <- impute_values[[v]]
  }
  
  dat$log1p_wbc_max_pre24 <- log1p(dat$wbc_max_pre24)
  dat$log1p_platelet_min_pre24 <- log1p(dat$platelet_min_pre24)
  
  scaling_mean <- final_scaling_parameters$mean
  names(scaling_mean) <- final_scaling_parameters$variable
  
  scaling_sd <- final_scaling_parameters$sd
  names(scaling_sd) <- final_scaling_parameters$variable
  
  dat$age_z <- (dat$age - scaling_mean[["age"]]) / scaling_sd[["age"]]
  dat$hr_mean_pre6_z <- (dat$hr_mean_pre6 - scaling_mean[["hr_mean_pre6"]]) / scaling_sd[["hr_mean_pre6"]]
  dat$map_min_pre6_z <- (dat$map_min_pre6 - scaling_mean[["map_min_pre6"]]) / scaling_sd[["map_min_pre6"]]
  dat$bicarbonate_min_pre24_z <- (dat$bicarbonate_min_pre24 - scaling_mean[["bicarbonate_min_pre24"]]) / scaling_sd[["bicarbonate_min_pre24"]]
  dat$log1p_wbc_max_pre24_z <- (dat$log1p_wbc_max_pre24 - scaling_mean[["log1p_wbc_max_pre24"]]) / scaling_sd[["log1p_wbc_max_pre24"]]
  dat$log1p_platelet_min_pre24_z <- (dat$log1p_platelet_min_pre24 - scaling_mean[["log1p_platelet_min_pre24"]]) / scaling_sd[["log1p_platelet_min_pre24"]]
  dat$vaso_agent_count_pre6_z <- (dat$vaso_agent_count_pre6 - scaling_mean[["vaso_agent_count_pre6"]]) / scaling_sd[["vaso_agent_count_pre6"]]
  
  coef <- final_coefficients
  
  lp <- coef[["(Intercept)"]] +
    coef[["age_z"]] * dat$age_z +
    coef[["male"]] * dat$male +
    coef[["hr_mean_pre6_z"]] * dat$hr_mean_pre6_z +
    coef[["map_min_pre6_z"]] * dat$map_min_pre6_z +
    coef[["bicarbonate_min_pre24_z"]] * dat$bicarbonate_min_pre24_z +
    coef[["log1p_wbc_max_pre24_z"]] * dat$log1p_wbc_max_pre24_z +
    coef[["log1p_platelet_min_pre24_z"]] * dat$log1p_platelet_min_pre24_z +
    coef[["vaso_agent_count_pre6_z"]] * dat$vaso_agent_count_pre6_z
  
  predicted_risk <- 1 / (1 + exp(-lp))
  
  return(
    data.frame(
      predicted_risk = predicted_risk
    )
  )
}

# 9. 用原始变量自检预测函数是否能复现 pred_final
raw_for_check <- model_core_v1[
  ,
  c(
    "cohort_source",
    "record_id",
    "outcome_escalation_24h",
    final_raw_vars
  )
]

pred_by_function <- predict_ami_noaf_escalation(raw_for_check)
raw_for_check$pred_by_function <- pred_by_function$predicted_risk

reference_pred <- rbind(
  train_mimic_final[, c("cohort_source", "record_id", "pred_final")],
  test_eicu_final[, c("cohort_source", "record_id", "pred_final")]
)

prediction_check_data <- merge(
  raw_for_check[, c("cohort_source", "record_id", "pred_by_function")],
  reference_pred,
  by = c("cohort_source", "record_id"),
  all.x = TRUE,
  all.y = FALSE
)

prediction_check_data$abs_diff <- abs(
  prediction_check_data$pred_by_function - prediction_check_data$pred_final
)

prediction_reproducibility_check <- data.frame(
  n_checked = nrow(prediction_check_data),
  missing_reference_pred_n = sum(is.na(prediction_check_data$pred_final)),
  max_abs_diff = max(prediction_check_data$abs_diff, na.rm = TRUE),
  mean_abs_diff = mean(prediction_check_data$abs_diff, na.rm = TRUE),
  median_abs_diff = median(prediction_check_data$abs_diff, na.rm = TRUE)
)

prediction_reproducibility_check$max_abs_diff <- signif(
  prediction_reproducibility_check$max_abs_diff,
  6
)

prediction_reproducibility_check$mean_abs_diff <- signif(
  prediction_reproducibility_check$mean_abs_diff,
  6
)

prediction_reproducibility_check$median_abs_diff <- signif(
  prediction_reproducibility_check$median_abs_diff,
  6
)

# 10. 导出模型实现相关文件
write.csv(
  data.frame(required_raw_variable = final_raw_vars),
  file = file.path(result_dir, "Final_model_required_raw_variables.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  final_transformation_table,
  file = file.path(result_dir, "Final_model_transformation_table.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  final_imputation_values,
  file = file.path(result_dir, "Final_model_imputation_values.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  final_scaling_parameters,
  file = file.path(result_dir, "Final_model_scaling_parameters.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  final_coefficients_for_implementation,
  file = file.path(result_dir, "Final_model_coefficients_for_implementation.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  prediction_reproducibility_check,
  file = file.path(result_dir, "Final_model_reproducibility_check.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 11. 保存模型对象
saveRDS(
  final_fit,
  file = file.path(result_dir, "final_fit_model.rds")
)

saveRDS(
  list(
    final_model_name = final_model_name,
    final_raw_vars = final_raw_vars,
    final_model_vars = final_model_vars,
    final_transformation_table = final_transformation_table,
    final_imputation_values = final_imputation_values,
    final_scaling_parameters = final_scaling_parameters,
    final_coefficients_for_implementation = final_coefficients_for_implementation
  ),
  file = file.path(result_dir, "final_model_implementation_parameters.rds")
)

# 12. 导出sessionInfo
sink(file.path(result_dir, "sessionInfo_final_analysis.txt"))
cat("AMI-NOAF final model analysis session information\n")
cat("Generated at: ", as.character(Sys.time()), "\n\n")
print(sessionInfo())
sink()

# 13. 导出最终文件清单
all_final_files <- list.files(
  result_dir,
  recursive = TRUE,
  full.names = TRUE
)

file_info <- file.info(all_final_files)

final_file_manifest <- data.frame(
  file = gsub(paste0(normalizePath(result_dir, winslash = "/"), "/"), "", normalizePath(all_final_files, winslash = "/")),
  size_kb = round(file_info$size / 1024, 2),
  modified_time = as.character(file_info$mtime),
  stringsAsFactors = FALSE
)

write.csv(
  final_file_manifest,
  file = file.path(result_dir, "Final_analysis_file_manifest.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 14. 保存最终可复现包RData
save(
  final_fit,
  final_model_name,
  final_model_vars,
  final_raw_vars,
  final_transformation_table,
  final_imputation_values,
  final_scaling_parameters,
  final_coefficients_for_implementation,
  predict_ami_noaf_escalation,
  prediction_reproducibility_check,
  final_file_manifest,
  file = file.path(result_dir, "AMI_NOAF_final_reproducibility_package.RData")
)

cat("\nStep 14完成：最终模型可复现包已导出。\n")

cat("\n1. 最终模型所需原始变量：\n")
print(final_raw_vars)

cat("\n2. 最终模型转换说明：\n")
print(final_transformation_table)

cat("\n3. 最终模型填补参数：\n")
print(final_imputation_values)

cat("\n4. 最终模型标准化参数：\n")
print(final_scaling_parameters)

cat("\n5. 最终模型系数：\n")
print(final_coefficients_for_implementation)

cat("\n6. 预测函数复现检查：\n")
print(prediction_reproducibility_check)

cat("\n7. final_results文件夹中的文件：\n")
print(list.files(result_dir))

cat("\n8. figures文件夹中的文件：\n")
print(list.files(fig_dir))

# ============================================================
# Step 15: Final analysis close-out checklist and summary
# ============================================================

result_dir <- file.path(data_dir, "final_results")
fig_dir <- file.path(data_dir, "final_results", "figures")

# 1. 定义应当存在的关键结果文件
required_result_files <- c(
  "Table_1_cohort_characteristics_fixed.csv",
  "Table_S1_characteristics_by_outcome_fixed.csv",
  "Table_S2_missingness_core_variables_fixed.csv",
  "Table_final_model_OR.csv",
  "Table_final_model_performance.csv",
  "Table_final_model_internal_validation.csv",
  "Table_final_model_risk_groups.csv",
  "Table_model_comparison.csv",
  "Table_S3_threshold_performance.csv",
  "Table_S4_decision_curve_net_benefit.csv",
  "Final_model_equation.txt",
  "Final_model_required_raw_variables.csv",
  "Final_model_transformation_table.csv",
  "Final_model_imputation_values.csv",
  "Final_model_scaling_parameters.csv",
  "Final_model_coefficients_for_implementation.csv",
  "Final_model_predict_function.R",
  "Final_model_reproducibility_check.csv",
  "final_fit_model.rds",
  "final_model_implementation_parameters.rds",
  "sessionInfo_final_analysis.txt",
  "Final_analysis_file_manifest.csv",
  "AMI_NOAF_final_reproducibility_package.RData"
)

required_figure_files <- c(
  "Figure_2_ROC_final_model.pdf",
  "Figure_2_ROC_final_model.png",
  "Figure_3_Calibration_final_model.pdf",
  "Figure_3_Calibration_final_model.png",
  "Figure_4_Risk_quintiles_final_model.pdf",
  "Figure_4_Risk_quintiles_final_model.png",
  "Figure_5_Model_comparison.pdf",
  "Figure_5_Model_comparison.png",
  "Figure_6_Decision_curve_final_model.pdf",
  "Figure_6_Decision_curve_final_model.png"
)

# 2. 检查文件是否存在
result_file_check <- data.frame(
  file = required_result_files,
  exists = file.exists(file.path(result_dir, required_result_files)),
  stringsAsFactors = FALSE
)

figure_file_check <- data.frame(
  file = required_figure_files,
  exists = file.exists(file.path(fig_dir, required_figure_files)),
  stringsAsFactors = FALSE
)

# 3. 读取关键表格，整理最终摘要
table_perf <- read.csv(
  file.path(result_dir, "Table_final_model_performance.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

table_internal <- read.csv(
  file.path(result_dir, "Table_final_model_internal_validation.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

table_risk <- read.csv(
  file.path(result_dir, "Table_final_model_risk_groups.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

table_repro <- read.csv(
  file.path(result_dir, "Final_model_reproducibility_check.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# 4. 生成人类可读的最终分析摘要
analysis_summary_lines <- c(
  "AMI-NOAF final model analysis summary",
  "====================================",
  "",
  paste0("Generated at: ", as.character(Sys.time())),
  "",
  "Final model:",
  "clinical_reduced_8",
  "",
  "Required raw variables:",
  "age, male, hr_mean_pre6, map_min_pre6, bicarbonate_min_pre24, wbc_max_pre24, platelet_min_pre24, vaso_agent_count_pre6",
  "",
  "Primary cohort:",
  "MIMIC-IV development cohort: n = 739, events = 243, event rate = 32.9%",
  "",
  "Exploratory external validation cohort:",
  "eICU cohort: n = 215, events = 40, event rate = 18.6%",
  "",
  "Final model apparent performance:",
  paste(capture.output(print(table_perf)), collapse = "\n"),
  "",
  "MIMIC-IV bootstrap internal validation:",
  paste(capture.output(print(table_internal)), collapse = "\n"),
  "",
  "Risk quintile table:",
  paste(capture.output(print(table_risk)), collapse = "\n"),
  "",
  "Prediction function reproducibility check:",
  paste(capture.output(print(table_repro)), collapse = "\n"),
  "",
  "Result file check:",
  paste(capture.output(print(result_file_check)), collapse = "\n"),
  "",
  "Figure file check:",
  paste(capture.output(print(figure_file_check)), collapse = "\n")
)

writeLines(
  analysis_summary_lines,
  con = file.path(result_dir, "Final_analysis_summary.txt"),
  useBytes = TRUE
)

# 5. 导出检查表
write.csv(
  result_file_check,
  file = file.path(result_dir, "Final_required_result_file_check.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  figure_file_check,
  file = file.path(result_dir, "Final_required_figure_file_check.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 6. 保存最终收尾RData
save(
  result_file_check,
  figure_file_check,
  table_perf,
  table_internal,
  table_risk,
  table_repro,
  analysis_summary_lines,
  file = file.path(result_dir, "AMI_NOAF_step15_final_closeout.RData")
)

cat("\nStep 15完成：最终分析收尾文件已生成。\n")

cat("\n1. 结果文件完整性检查：\n")
print(result_file_check)

cat("\n2. 图片文件完整性检查：\n")
print(figure_file_check)

cat("\n3. 预测函数复现检查：\n")
print(table_repro)

cat("\n4. 最终分析摘要文件是否存在：\n")
print(file.exists(file.path(result_dir, "Final_analysis_summary.txt")))

cat("\n5. 当前final_results文件夹中的文件：\n")
print(list.files(result_dir))

# ============================================================
# Step 16: Figure 1 - Study design and cohort flow diagram
# ============================================================

# 1. 设置输出路径
result_dir <- file.path(data_dir, "final_results")
fig_dir <- file.path(data_dir, "final_results", "figures")

if (!dir.exists(result_dir)) {
  dir.create(result_dir, recursive = TRUE)
}

if (!dir.exists(fig_dir)) {
  dir.create(fig_dir, recursive = TRUE)
}

# 2. 加载ggplot2
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  install.packages("ggplot2")
}

library(ggplot2)

# 3. 定义节点
nodes <- data.frame(
  panel = c(
    rep("A. MIMIC-IV development cohort", 6),
    rep("B. eICU exploratory validation cohort", 6),
    rep("C. Modeling and evaluation workflow", 6)
  ),
  node_id = c(
    "m1", "m2", "m3", "m4", "m5", "m6",
    "e1", "e2", "e3", "e4", "e5", "e6",
    "w1", "w2", "w3", "w4", "w5", "w6"
  ),
  x = c(
    rep(0, 6),
    rep(0, 6),
    rep(0, 6)
  ),
  y = c(
    5, 4, 3, 2, 1, 0,
    5, 4, 3, 2, 1, 0,
    5, 4, 3, 2, 1, 0
  ),
  label = c(
    "AMI ICU adult first ICU stays\nn = 7635",
    "Exclude prior or baseline AF/AFL\nRemaining n = 6871",
    "Conservative ICU-onset NOAF/AFL candidates\nn = 893",
    "Observable for 24 h after NOAF/AFL onset\nFinal MIMIC-IV cohort n = 739",
    "Circulatory treatment escalation within 24 h\nn = 243 (32.9%)",
    "No circulatory treatment escalation within 24 h\nn = 496 (67.1%)",
    
    "Strict AMI ICU stays\neICU-CRD n = 9282",
    "Exclude pre-existing or early AF/AFL\nRemaining n = 8319",
    "Diagnosis-offset NOAF/AFL candidates\nn = 246",
    "Observable for 24 h after NOAF/AFL onset\nFinal eICU cohort n = 215",
    "Circulatory treatment escalation within 24 h\nn = 40 (18.6%)",
    "No circulatory treatment escalation within 24 h\nn = 175 (81.4%)",
    
    "Prediction time point\nNOAF/AFL onset",
    "Pre-onset EHR predictors\n6-h vital signs, 24-h laboratory tests,\nand vasoactive/inotropic support",
    "Final interpretable logistic model\n8 routinely available predictors",
    "Internal validation in MIMIC-IV\nBootstrap optimism correction",
    "Exploratory validation in eICU\nDiscrimination, calibration, and recalibration",
    "Clinical utility assessment\nRisk quintiles, threshold metrics,\nand decision curve analysis"
  ),
  type = c(
    "cohort", "exclusion", "cohort", "final", "event", "nonevent",
    "cohort", "exclusion", "cohort", "final", "event", "nonevent",
    "workflow", "workflow", "model", "validation", "validation", "utility"
  ),
  stringsAsFactors = FALSE
)

# 4. 节点宽度和高度
nodes$w <- 2.35
nodes$h <- 0.62

# 5. 定义箭头
arrows <- data.frame(
  panel = c(
    rep("A. MIMIC-IV development cohort", 5),
    rep("B. eICU exploratory validation cohort", 5),
    rep("C. Modeling and evaluation workflow", 5)
  ),
  x = 0,
  xend = 0,
  y = c(
    4.65, 3.65, 2.65, 1.65, 0.65,
    4.65, 3.65, 2.65, 1.65, 0.65,
    4.65, 3.65, 2.65, 1.65, 0.65
  ),
  yend = c(
    4.35, 3.35, 2.35, 1.35, 0.35,
    4.35, 3.35, 2.35, 1.35, 0.35,
    4.35, 3.35, 2.35, 1.35, 0.35
  ),
  stringsAsFactors = FALSE
)

# 6. 手动设置节点类别顺序
nodes$type <- factor(
  nodes$type,
  levels = c(
    "cohort",
    "exclusion",
    "final",
    "event",
    "nonevent",
    "workflow",
    "model",
    "validation",
    "utility"
  )
)

# 7. 绘图
fig1_flow <- ggplot() +
  geom_segment(
    data = arrows,
    aes(x = x, y = y, xend = xend, yend = yend),
    linewidth = 0.45,
    arrow = arrow(length = unit(0.16, "cm")),
    lineend = "round"
  ) +
  geom_rect(
    data = nodes,
    aes(
      xmin = x - w / 2,
      xmax = x + w / 2,
      ymin = y - h / 2,
      ymax = y + h / 2,
      linetype = type
    ),
    fill = "white",
    linewidth = 0.55
  ) +
  geom_text(
    data = nodes,
    aes(x = x, y = y, label = label),
    size = 3.15,
    lineheight = 0.92
  ) +
  facet_wrap(~panel, nrow = 1) +
  coord_cartesian(xlim = c(-1.35, 1.35), ylim = c(-0.55, 5.55), clip = "off") +
  labs(
    title = "Study design, cohort selection, and model evaluation workflow"
  ) +
  theme_void(base_size = 12) +
  theme(
    legend.position = "none",
    strip.text = element_text(size = 12, face = "bold", margin = margin(b = 8)),
    plot.title = element_text(hjust = 0.5, size = 14, face = "bold", margin = margin(b = 12)),
    panel.spacing = unit(1.2, "lines"),
    plot.margin = margin(10, 10, 10, 10)
  )

print(fig1_flow)

# 8. 保存图片
ggsave(
  filename = file.path(fig_dir, "Figure_1_Study_design_and_cohort_flow.pdf"),
  plot = fig1_flow,
  width = 11.5,
  height = 7,
  device = cairo_pdf
)

ggsave(
  filename = file.path(fig_dir, "Figure_1_Study_design_and_cohort_flow.png"),
  plot = fig1_flow,
  width = 11.5,
  height = 7,
  dpi = 600
)

# 9. 导出绘图数据
write.csv(
  nodes,
  file = file.path(fig_dir, "Figure_1_nodes_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  arrows,
  file = file.path(fig_dir, "Figure_1_arrows_data.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

# 10. 保存RData
save(
  fig1_flow,
  nodes,
  arrows,
  file = file.path(fig_dir, "AMI_NOAF_step16_figure1_flow_diagram.RData")
)

cat("\nStep 16完成：Figure 1研究流程图已导出。\n")

cat("\n1. Figure 1 PDF是否存在：\n")
print(file.exists(file.path(fig_dir, "Figure_1_Study_design_and_cohort_flow.pdf")))

cat("\n2. Figure 1 PNG是否存在：\n")
print(file.exists(file.path(fig_dir, "Figure_1_Study_design_and_cohort_flow.png")))

cat("\n3. figures文件夹中的文件：\n")
print(list.files(fig_dir))

# ============================================================
# Create compact Table 3 for JMIR main manuscript
# ============================================================

result_dir <- file.path(data_dir, "final_results")

# 读取最终模型性能表
table_perf <- read.csv(
  file.path(result_dir, "Table_final_model_performance.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

# 读取内部验证表
table_internal <- read.csv(
  file.path(result_dir, "Table_final_model_internal_validation.csv"),
  stringsAsFactors = FALSE,
  check.names = FALSE
)

cat("\n性能表字段名：\n")
print(names(table_perf))

cat("\n内部验证表字段名：\n")
print(names(table_internal))

# ============================================================
# 手动生成适合正文展示的 Table 3
# 使用最终确认过的核心结果
# ============================================================

table3_main_model_performance <- data.frame(
  Cohort = c(
    "MIMIC-IV development cohort",
    "eICU-CRD exploratory validation cohort"
  ),
  `No. of patients` = c(739, 215),
  `Events, n (%)` = c(
    "243 (32.9)",
    "40 (18.6)"
  ),
  `AUC (95% CI)` = c(
    "0.770 (0.732-0.803)",
    "0.700 (0.613-0.793)"
  ),
  `Brier score (95% CI)` = c(
    "0.180 (0.165-0.196)",
    "0.165 (0.141-0.189)"
  ),
  `Calibration intercept (95% CI)` = c(
    "0.000 (-0.174 to 0.159)",
    "-0.865 (-1.291 to -0.488)"
  ),
  `Calibration slope (95% CI)` = c(
    "1.000 (0.801-1.228)",
    "0.727 (0.418-1.142)"
  ),
  `Optimism-corrected AUC` = c(
    "0.757",
    "NA"
  ),
  `Optimism-corrected calibration slope` = c(
    "0.932",
    "NA"
  ),
  check.names = FALSE
)

# 导出正文 Table 3
write.csv(
  table3_main_model_performance,
  file = file.path(result_dir, "Table_3_main_model_performance_JMIR.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\nTable 3正文主表：\n")
print(table3_main_model_performance)

cat("\nTable 3是否成功导出：\n")
print(file.exists(file.path(result_dir, "Table_3_main_model_performance_JMIR.csv")))

# ============================================================
# Generate manuscript-ready Table 3
# Model performance + internal validation combined
# ============================================================

result_dir <- file.path(data_dir, "final_results")

table3_combined <- data.frame(
  `Cohort / validation setting` = c(
    "MIMIC-IV, apparent performance",
    "MIMIC-IV, bootstrap optimism-corrected performance",
    "eICU-CRD, exploratory external validation",
    "eICU-CRD, intercept-updated calibration analysis"
  ),
  n = c(
    739,
    739,
    215,
    215
  ),
  `Events, n (%)` = c(
    "243 (32.9)",
    "243 (32.9)",
    "40 (18.6)",
    "40 (18.6)"
  ),
  `AUC (95% CI)` = c(
    "0.770 (0.732-0.803)",
    "0.757",
    "0.700 (0.613-0.793)",
    "0.700"
  ),
  `Brier score (95% CI)` = c(
    "0.180 (0.165-0.196)",
    "0.185",
    "0.165 (0.141-0.189)",
    "0.142"
  ),
  `Calibration intercept (95% CI)` = c(
    "0.000 (-0.174 to 0.159)",
    "0.001",
    "-0.865 (-1.291 to -0.488)",
    "0.000"
  ),
  `Calibration slope (95% CI)` = c(
    "1.000 (0.801-1.228)",
    "0.932",
    "0.727 (0.418-1.142)",
    "0.727"
  ),
  check.names = FALSE
)

write.csv(
  table3_combined,
  file = file.path(result_dir, "Table_3_Model_performance_combined.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

cat("\nTable 3 已生成：\n")
print(table3_combined)

cat("\n文件是否存在：\n")
print(file.exists(file.path(result_dir, "Table_3_Model_performance_combined.csv")))