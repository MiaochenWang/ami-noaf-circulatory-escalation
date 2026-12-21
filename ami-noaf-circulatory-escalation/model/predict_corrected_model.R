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
