
library(tidyverse)
library(forecast)
library(bsts)
library(keras3)
library(zoo)
library(lubridate)

month_data <- read_csv(input_file("national_monthly_2005_2024.csv"), show_col_types = FALSE)

month_data  <- month_data  %>% filter(
  !disease_EN %in% c("Schistosomiasis","Neonatal Tetanus")
)

# ============================================================
# 1. 检查原始数据与字段完整性
# ============================================================
required_columns <- c(
  "region", "region_EN", "disease", "disease_EN",
  "time", "incidence", "mortality"
)

missing_columns <- setdiff(required_columns, colnames(month_data))
if (length(missing_columns) > 0) {
  stop(paste0("缺少必要字段：", paste(missing_columns, collapse = ", ")))
}

# ============================================================
# 2. 字段类型转换与异常值校验
# ============================================================
month_data_clean <- month_data %>%
  mutate(
    time = as.Date(time),
    incidence = as.numeric(incidence),
    mortality = as.numeric(mortality)
  )

if (any(month_data_clean$incidence < 0, na.rm = TRUE)) {
  stop("incidence 存在负值，请先检查并清洗数据。")
}

# ============================================================
# 3. 构建传播途径映射字典 (Transmission Group Mapping)
# ============================================================
transmission_map <- tibble::tribble(
  ~disease_EN,                        ~transmission_group,

  # Respiratory
  "Measles",                       "Respiratory",
  "Pertussis",                     "Respiratory",
  "Meningococcal Meningitis",      "Respiratory",
  "Scarlet Fever",                 "Respiratory",
  "Pulmonary Tuberculosis",        "Respiratory",

  # Fecal-Oral
  "Hepatitis A",                   "Fecal-Oral",
  "Hepatitis E",                   "Fecal-Oral",
  "Dysentery",                     "Fecal-Oral",
  "Typhoid and Paratyphoid Fever", "Fecal-Oral",

  # Blood and Sexual
  "AIDS",                          "Sexual and Blood-borne",
  "Hepatitis B",                   "Sexual and Blood-borne",
  "Hepatitis C",                   "Sexual and Blood-borne",
  "Syphilis",                      "Sexual and Blood-borne",
  "Gonorrhea",                     "Sexual and Blood-borne",

  # Vector-borne
  "Japanese Encephalitis",         "Vector-borne",
  "Dengue Fever",                  "Vector-borne",
  "Malaria",                       "Vector-borne",

  # Zoonotic
  "Brucellosis"  ,                 "Zoonotic",
  "Rabies"   ,                     "Zoonotic",
  "Leptospirosis" ,                "Zoonotic",
  "Anthrax" ,                      "Zoonotic",
   "Hemorrhagic Fever",             "Zoonotic"
)

cat("传播途径类别疾病数统计：\n")
print(table(transmission_map$transmission_group))

# ============================================================
# 4. 关联传播途径并校验未匹配实体
# ============================================================
month_data_grouped <- month_data_clean %>%
  left_join(transmission_map, by = "disease_EN")

unclassified <- month_data_grouped %>%
  filter(is.na(transmission_group)) %>%
  distinct(disease_EN)

if (nrow(unclassified) > 0) {
  warning("以下疾病未能成功匹配传播途径：")
  print(unclassified)
}

# ============================================================
# 5. 生成单疾病月度数据 (Disease Level)
# ============================================================
disease_data <- month_data_clean %>%
  group_by(disease_EN, time) %>%
  summarise(
    incidence = sum(incidence, na.rm = TRUE),
    mortality = sum(mortality, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(disease_EN, time)

cat("单疾病类别数：", n_distinct(disease_data$disease_EN), "\n")

# ============================================================
# 6. 生成传播途径分组月度数据 (Transmission Group Level)
# ============================================================
transmission_data <- month_data_grouped %>%
  filter(!is.na(transmission_group)) %>%
  group_by(transmission_group, time) %>%
  summarise(
    incidence = sum(incidence, na.rm = TRUE),
    mortality = sum(mortality, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(transmission_group, time)

cat("传播途径大类数：", n_distinct(transmission_data$transmission_group), "\n")

# ============================================================
# 7. 生成乙类传染病总体数据 (Overall Total Level)
# ============================================================
total_NIDs_data <- month_data_clean %>%
  group_by(time) %>%
  summarise(
    incidence = sum(incidence, na.rm = TRUE),
    mortality = sum(mortality, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(disease_EN = "Total_Class_B_NIDs") %>%
  select(disease_EN, time, incidence, mortality) %>%
  arrange(time)


# 1. 对齐字段并添加层级标识 Level
df_disease_std <- disease_data %>%
  mutate(Level = "Single_Disease")

df_transmission_std <- transmission_data %>%
  # 将传播途径名称重命名为 disease_EN，以便与单病种字段对齐
  rename(disease_EN = transmission_group) %>%
  mutate(Level = "Transmission_Group")

df_total_std <- total_NIDs_data %>%
  mutate(Level = "Overall_Total")


all_modeling_data <- bind_rows(
  df_disease_std,
  df_transmission_std,
  df_total_std
) %>%
  arrange(Level, disease_EN, time)





# ============================================================
# 1. 全局参数
# ============================================================
global_seed <- 20231007
set.seed(global_seed)
keras3::set_random_seed(global_seed)

# LSTM：控制模型复杂度，降低小样本过拟合风险
lookback <- 12L
lstm_units <- 16L
lstm_dropout <- 0.20
lstm_epochs <- 200L
lstm_batch_size <- 4L
lstm_patience <- 10L
lstm_validation_fraction <- 0.20

# BSTS
bsts_niter <- 2000L
bsts_burn_fraction <- 0.10

# 是否允许对incidence进行跨月加总
enable_additive_summaries <- TRUE

# 时间范围
train_start <- as.Date("2005-01-01")
train_end <- as.Date("2014-12-01")
valid_start <- as.Date("2015-01-01")
valid_end <- as.Date("2019-12-01")
future_start <- as.Date("2020-01-01")
future_end <- as.Date("2024-12-01")

valid_dates <- seq(valid_start, valid_end, by = "month")
future_dates <- seq(future_start, future_end, by = "month")
expected_precovid_dates <- seq(train_start, valid_end, by = "month")

h_valid <- length(valid_dates)
h_future <- length(future_dates)

stopifnot(h_valid == 60L, h_future == 60L)

cat("验证期长度：", h_valid, "个月\n")
cat("反事实预测长度：", h_future, "个月\n")

# ============================================================
# 2. 数据标准化与完整性检查
# ============================================================

month_data_model <- all_modeling_data %>%
  mutate(Month = as.Date(zoo::as.yearmon(time))) %>%
  arrange(disease_EN, Month)

# 2. 自动获取全部 31 个建模实体列表（24单病 + 6传播途径 + 1总计）
disease_list <- sort(unique(month_data_model$disease_EN))
cat("待循环建模的序列总数：", length(disease_list), "\n")

duplicate_check <- month_data_model %>%
  count(disease_EN, Month, name = "n") %>%
  filter(n > 1)

if (nrow(duplicate_check) > 0) {
  print(duplicate_check)
  stop("发现同一疾病同一月份存在重复记录，请先清洗数据。")
}

if (any(!is.finite(month_data_model$incidence), na.rm = TRUE)) {
  stop("incidence中存在Inf或-Inf，请先清洗数据。")
}

# ============================================================
# 3. 通用工具函数
# ============================================================
safe_run <- function(expr, model_name, disease_name) {
  tryCatch(
    expr,
    error = function(e) {
      warning(
        sprintf("[%s] %s运行失败：%s", disease_name, model_name, conditionMessage(e)),
        call. = FALSE
      )
      NULL
    }
  )
}

make_lstm_sequences <- function(x, lookback = 12L) {
  n_samples <- length(x) - lookback
  if (n_samples <= 0) stop("残差序列过短，无法构建LSTM监督样本。")
  X <- array(0, dim = c(n_samples, lookback, 1))
  Y <- matrix(0, nrow = n_samples, ncol = 1)
  for (i in seq_len(n_samples)) {
    X[i, , 1] <- x[i:(i + lookback - 1)]
    Y[i, 1] <- x[i + lookback]
  }
  list(X = X, Y = Y)
}

fit_residual_lstm <- function(residuals_raw, lookback = 12L, seed = global_seed) {
  residuals_raw <- residuals_raw[is.finite(residuals_raw)]
  if (length(residuals_raw) <= lookback + 20L) {
    stop("有效残差数量过少，无法稳定训练LSTM。")
  }

  res_mean <- mean(residuals_raw)
  res_sd <- sd(residuals_raw)
  if (!is.finite(res_sd) || res_sd < 1e-8) res_sd <- 1

  residuals_scaled <- (residuals_raw - res_mean) / res_sd
  seq_data <- make_lstm_sequences(residuals_scaled, lookback)
  n_samples <- dim(seq_data$X)[1]

  n_val <- max(12L, floor(n_samples * lstm_validation_fraction))
  if ((n_samples - n_val) < 24L) {
    n_val <- max(6L, floor(n_samples * 0.15))
  }
  n_train <- n_samples - n_val
  if (n_train < 24L || n_val < 1L) stop("LSTM训练/内部验证样本不足。")

  train_idx <- seq_len(n_train)
  val_idx <- (n_train + 1L):n_samples

  X_train <- seq_data$X[train_idx, , , drop = FALSE]
  Y_train <- seq_data$Y[train_idx, , drop = FALSE]
  X_val <- seq_data$X[val_idx, , , drop = FALSE]
  Y_val <- seq_data$Y[val_idx, , drop = FALSE]

  keras3::clear_session()
  keras3::set_random_seed(seed)

  model <- keras_model_sequential()
  model$add(layer_input(shape = c(lookback, 1)))
  model$add(layer_lstm(units = lstm_units, dropout = lstm_dropout))
  model$add(layer_dense(units = 1))
  model$compile(
    loss = "mse",
    optimizer = optimizer_adam(learning_rate = 0.001)
  )

  early_stop <- callback_early_stopping(
    monitor = "val_loss",
    patience = lstm_patience,
    restore_best_weights = TRUE
  )

  model$fit(
    X_train, Y_train,
    epochs = lstm_epochs,
    batch_size = lstm_batch_size,
    validation_data = list(X_val, Y_val),
    shuffle = FALSE,
    callbacks = list(early_stop),
    verbose = 0
  )

  val_pred_scaled <- as.numeric(model$predict(X_val, verbose = 0))
  val_error_scaled <- as.numeric(Y_val) - val_pred_scaled
  validation_rmse <- sqrt(mean(val_error_scaled^2)) * res_sd

  list(
    model = model,
    residual_mean = res_mean,
    residual_sd = res_sd,
    validation_rmse = validation_rmse,
    validation_errors = val_error_scaled * res_sd,
    last_scaled = tail(residuals_scaled, lookback)
  )
}

forecast_residual_lstm <- function(lstm_object, h, lookback = 12L) {
  last_res <- lstm_object$last_scaled
  pred_scaled <- numeric(h)
  for (i in seq_len(h)) {
    input_x <- array(last_res, dim = c(1, lookback, 1))
    next_res <- as.numeric(lstm_object$model$predict(input_x, verbose = 0))[1]
    pred_scaled[i] <- next_res
    last_res <- c(last_res[-1], next_res)
  }
  pred_scaled * lstm_object$residual_sd + lstm_object$residual_mean
}

calculate_metrics <- function(actual, predicted, train_series, seasonal_period = 12L) {
  actual <- as.numeric(actual)
  predicted <- as.numeric(predicted)
  train_series <- as.numeric(train_series)

  idx <- is.finite(actual) & is.finite(predicted)
  actual <- actual[idx]
  predicted <- predicted[idx]

  if (length(actual) == 0) {
    return(c(
      RMSE = NA_real_, MAE = NA_real_, MAPE_percent = NA_real_,
      SMAPE_percent = NA_real_, MASE = NA_real_
    ))
  }

  error <- actual - predicted
  RMSE <- sqrt(mean(error^2))
  MAE <- mean(abs(error))

  nonzero <- actual != 0
  MAPE <- if (any(nonzero)) {
    mean(abs(error[nonzero] / actual[nonzero])) * 100
  } else {
    NA_real_
  }

  denominator <- abs(actual) + abs(predicted)
  SMAPE <- mean(ifelse(denominator == 0, 0, 200 * abs(error) / denominator))

  n_train <- length(train_series)
  if (n_train <= seasonal_period) {
    MASE <- NA_real_
  } else {
    mase_scale <- mean(
      abs(
        train_series[(seasonal_period + 1L):n_train] -
          train_series[1L:(n_train - seasonal_period)]
      ),
      na.rm = TRUE
    )
    MASE <- if (is.finite(mase_scale) && mase_scale > 0) MAE / mase_scale else NA_real_
  }

  c(
    RMSE = RMSE,
    MAE = MAE,
    MAPE_percent = MAPE,
    SMAPE_percent = SMAPE,
    MASE = MASE
  )
}

calculate_interval_metrics <- function(actual, lower, upper, alpha = 0.05) {
  actual <- as.numeric(actual)
  lower <- as.numeric(lower)
  upper <- as.numeric(upper)

  idx <- is.finite(actual) & is.finite(lower) & is.finite(upper)
  actual <- actual[idx]
  lower <- lower[idx]
  upper <- upper[idx]

  if (length(actual) == 0) {
    return(c(PICP95 = NA_real_, MPIW95 = NA_real_, IntervalScore95 = NA_real_))
  }

  lower2 <- pmin(lower, upper)
  upper2 <- pmax(lower, upper)
  width <- upper2 - lower2

  PICP95 <- mean(actual >= lower2 & actual <= upper2)
  MPIW95 <- mean(width)
  interval_score <- width +
    (2 / alpha) * (lower2 - actual) * (actual < lower2) +
    (2 / alpha) * (actual - upper2) * (actual > upper2)

  c(
    PICP95 = PICP95,
    MPIW95 = MPIW95,
    IntervalScore95 = mean(interval_score)
  )
}

rank_metric <- function(x) {
  x <- as.numeric(x)
  ok <- is.finite(x)
  out <- rep(NA_real_, length(x))

  if (!any(ok)) return(rep(length(x) + 1, length(x)))

  out[ok] <- rank(x[ok], ties.method = "average")
  penalty <- max(out[ok]) + 1
  out[!ok] <- penalty
  out
}

# 对近似正态的log尺度预测进行原尺度均值偏倚校正。
# lower/upper仍按预测分位数直接反变换，因此为原尺度95%预测区间。
backtransform_log_forecast <- function(mean_log, lower_log, upper_log, level = 0.95) {
  mean_log <- as.numeric(mean_log)
  lower_log <- as.numeric(lower_log)
  upper_log <- as.numeric(upper_log)

  z_value <- qnorm(1 - (1 - level) / 2)
  se_log <- (upper_log - lower_log) / (2 * z_value)
  se_log[!is.finite(se_log) | se_log < 0] <- 0

  point_raw <- exp(mean_log + 0.5 * se_log^2) - 1
  lower_raw <- exp(lower_log) - 1
  upper_raw <- exp(upper_log) - 1

  list(
    mean = pmax(0, point_raw),
    lower = pmax(0, pmin(lower_raw, upper_raw)),
    upper = pmax(0, pmax(lower_raw, upper_raw)),
    se_log = se_log
  )
}

# ============================================================
# 4. 统一模型预测函数
# ============================================================
fit_forecast_model <- function(model_name, train_log, h, seed, disease_name) {
  safe_run({
    if (model_name == "SNAIVE") {
      fc <- forecast::snaive(train_log, h = h, level = 95)
      raw <- backtransform_log_forecast(
        mean_log = fc$mean,
        lower_log = fc$lower[, 1],
        upper_log = fc$upper[, 1]
      )
      return(list(
        predicted = raw$mean,
        lower = raw$lower,
        upper = raw$upper,
        pi_method = "Seasonal naive native 95% PI; log-normal mean bias adjustment",
        diagnostic = "SNAIVE"
      ))
    }

    if (model_name == "ETS") {
      fit <- forecast::ets(train_log, ic = "aicc")
      fc <- forecast::forecast(fit, h = h, level = 95)
      raw <- backtransform_log_forecast(
        mean_log = fc$mean,
        lower_log = fc$lower[, 1],
        upper_log = fc$upper[, 1]
      )
      detail <- if (!is.null(fit$method)) as.character(fit$method) else "ETS"
      return(list(
        predicted = raw$mean,
        lower = raw$lower,
        upper = raw$upper,
        pi_method = "ETS analytic 95% PI on log scale; log-normal mean bias adjustment",
        diagnostic = detail
      ))
    }

    if (model_name == "SARIMA") {
      fit <- forecast::auto.arima(
        train_log,
        seasonal = TRUE,
        ic = "aicc",
        stepwise = FALSE,
        approximation = FALSE
      )
      fc <- forecast::forecast(fit, h = h, level = 95)
      raw <- backtransform_log_forecast(
        mean_log = fc$mean,
        lower_log = fc$lower[, 1],
        upper_log = fc$upper[, 1]
      )
      ord <- forecast::arimaorder(fit)
      detail <- paste0(
        "ARIMA(", ord["p"], ",", ord["d"], ",", ord["q"], ")(",
        ord["P"], ",", ord["D"], ",", ord["Q"], ")[", ord["Frequency"], "]"
      )
      return(list(
        predicted = raw$mean,
        lower = raw$lower,
        upper = raw$upper,
        pi_method = "SARIMA analytic 95% PI on log scale; log-normal mean bias adjustment",
        diagnostic = detail,
        fit = fit,
        forecast_log = fc
      ))
    }

    if (model_name == "TBATS") {
      fit <- forecast::tbats(
        train_log,
        use.box.cox = FALSE,
        use.trend = NULL,
        use.damped.trend = NULL
      )
      fc <- forecast::forecast(fit, h = h, level = 95)
      raw <- backtransform_log_forecast(
        mean_log = fc$mean,
        lower_log = fc$lower[, 1],
        upper_log = fc$upper[, 1]
      )
      detail <- if (!is.null(fit$method)) as.character(fit$method) else "TBATS"
      return(list(
        predicted = raw$mean,
        lower = raw$lower,
        upper = raw$upper,
        pi_method = "TBATS analytic 95% PI on log scale; log-normal mean bias adjustment",
        diagnostic = detail
      ))
    }

    if (model_name == "BSTS") {
      ss <- bsts::AddLocalLinearTrend(list(), train_log)
      ss <- bsts::AddSeasonal(ss, train_log, nseasons = 12)
      fit <- bsts::bsts(
        train_log,
        state.specification = ss,
        niter = bsts_niter,
        seed = seed,
        ping = 0
      )
      burn <- bsts::SuggestBurn(bsts_burn_fraction, fit)
      fc <- predict(
        fit,
        horizon = h,
        burn = burn,
        quantiles = c(0.025, 0.975),
        seed = seed
      )

      
     raw_draws <- expm1(fc$distribution)
     raw_draws[raw_draws < 0] <- 0
     raw_draws[!is.finite(raw_draws)] <- NA
     predicted_raw <- apply(raw_draws,2,median,na.rm = TRUE)
      lower_raw <- apply(raw_draws, 2, quantile, probs = 0.025, na.rm = TRUE)
      upper_raw <- apply(raw_draws, 2, quantile, probs = 0.975, na.rm = TRUE)

      sm <- summary(fit, burn = burn)
      detail <- paste0(
        "BSTS LLT+Seasonal12; burn=", burn,
        "; residual.sd=", round(sm$residual.sd, 4),
        "; prediction.sd=", round(sm$prediction.sd, 4),
        "; R2=", round(sm$rsquare, 4)
      )

      return(list(
        predicted = predicted_raw,
        lower = lower_raw,
        upper = upper_raw,
        pi_method = "BSTS posterior predictive 95% interval; draws back-transformed on original scale",
        diagnostic = detail
      ))
    }

    if (model_name == "Hybrid") {
      fit_sarima <- forecast::auto.arima(
        train_log,
        seasonal = TRUE,
        ic = "aicc",
        stepwise = FALSE,
        approximation = FALSE
      )
      sarima_fc <- forecast::forecast(fit_sarima, h = h, level = 95)

      res_full <- as.numeric(train_log) - as.numeric(fitted(fit_sarima))
      res_full <- res_full[is.finite(res_full)]

      lstm_fit <- fit_residual_lstm(
        residuals_raw = res_full,
        lookback = lookback,
        seed = seed
      )
      pred_res <- forecast_residual_lstm(
        lstm_object = lstm_fit,
        h = h,
        lookback = lookback
      )

      hybrid_mean_log <- as.numeric(sarima_fc$mean) + pred_res

      # Hybrid区间为近似不确定性合成：
      # SARIMA边际SE + LSTM内部时间顺序验证RMSE。
      # 由于两阶段误差并非严格独立，本区间仅作为近似PI并明确标记。
      z95 <- qnorm(0.975)
      se_sarima <- (
        as.numeric(sarima_fc$upper[, 1]) -
          as.numeric(sarima_fc$lower[, 1])
      ) / (2 * z95)

      # 递归预测不确定性随预测距离缓慢增加。
      # 该增长因子是保守近似，不作为严格概率证明。
      horizon_factor <- sqrt(1 + (seq_len(h) - 1) / max(h, 1))
      se_lstm <- lstm_fit$validation_rmse * horizon_factor
      se_hybrid <- sqrt(pmax(0, se_sarima^2 + se_lstm^2))

      lower_log <- hybrid_mean_log - z95 * se_hybrid
      upper_log <- hybrid_mean_log + z95 * se_hybrid
      raw <- backtransform_log_forecast(
        mean_log = hybrid_mean_log,
        lower_log = lower_log,
        upper_log = upper_log
      )

      ord <- forecast::arimaorder(fit_sarima)
      detail <- paste0(
        "SARIMA-LSTM; ARIMA(", ord["p"], ",", ord["d"], ",", ord["q"], ")(",
        ord["P"], ",", ord["D"], ",", ord["Q"], ")[", ord["Frequency"],
        "]; LSTM units=", lstm_units,
        "; dropout=", lstm_dropout,
        "; internal validation RMSE(log residual)=", round(lstm_fit$validation_rmse, 5)
      )

      return(list(
        predicted = raw$mean,
        lower = raw$lower,
        upper = raw$upper,
        pi_method = "Approximate SARIMA-LSTM composite 95% PI",
        diagnostic = detail
      ))
    }

    stop("未知模型：", model_name)
  }, model_name, disease_name)
}

# ============================================================
# 5. 疾病列表与全局结果容器
# ============================================================
disease_list <- sort(unique(month_data_model$disease_EN))
cat("待分析疾病数量：", length(disease_list), "\n")

all_eval_results_raw <- data.frame()
all_validation_predictions <- data.frame()
data_quality_report <- data.frame()
model_storage <- list()

# ============================================================
# 6. 阶段一：2015-2019独立长期验证与模型选择
# ============================================================
candidate_models <- c("SNAIVE", "ETS", "SARIMA", "TBATS", "BSTS", "Hybrid")

for (disease_index in seq_along(disease_list)) {
  disease_name <- disease_list[disease_index]
  message(sprintf("\n============== 验证评估：%s ==============", disease_name))

  temp_data <- month_data_model %>%
    filter(disease_EN == disease_name) %>%
    arrange(Month)

  missing_precovid <- setdiff(expected_precovid_dates, temp_data$Month)
  missing_future <- setdiff(future_dates, temp_data$Month)

  pre_idx_all <- match(expected_precovid_dates, temp_data$Month)
  pre_available <- temp_data$incidence[pre_idx_all]
  zero_precovid <- if (all(is.na(pre_available))) NA_integer_ else {
    sum(pre_available == 0, na.rm = TRUE)
  }

  data_quality_report <- bind_rows(
    data_quality_report,
    data.frame(
      Disease = disease_name,
      Missing_PreCOVID_Months = length(missing_precovid),
      Missing_2020_2024_Months = length(missing_future),
      Zero_PreCOVID_Months = zero_precovid,
      Future_Complete = length(missing_future) == 0
    )
  )

  if (length(missing_precovid) > 0) {
    warning(
      sprintf("[%s] 2005-2019缺失%d个月，跳过模型验证。", disease_name, length(missing_precovid)),
      call. = FALSE
    )
    next
  }

  pre_index <- match(expected_precovid_dates, temp_data$Month)
  pre_values <- temp_data$incidence[pre_index]

  if (any(is.na(pre_values)) || any(pre_values < 0)) {
    warning(sprintf("[%s] 疫情前序列存在NA或负值，跳过。", disease_name), call. = FALSE)
    next
  }

  ts_pre_covid_raw <- ts(pre_values, start = c(2005, 1), frequency = 12)
  ts_train_raw <- window(ts_pre_covid_raw, start = c(2005, 1), end = c(2014, 12))
  ts_valid_raw <- window(ts_pre_covid_raw, start = c(2015, 1), end = c(2019, 12))

  if (length(ts_train_raw) != 120L || length(ts_valid_raw) != 60L) {
    warning(sprintf("[%s] 训练/验证长度异常，跳过。", disease_name), call. = FALSE)
    next
  }

  ts_train_log <- log1p(ts_train_raw)
  model_outputs <- list()

  for (model_name in candidate_models) {
    out <- fit_forecast_model(
      model_name = model_name,
      train_log = ts_train_log,
      h = h_valid,
      seed = global_seed + disease_index,
      disease_name = disease_name
    )

    if (!is.null(out)) {
      length_ok <- length(out$predicted) == h_valid &&
        length(out$lower) == h_valid &&
        length(out$upper) == h_valid

      finite_ok <- any(is.finite(out$predicted))
      if (length_ok && finite_ok) {
        model_outputs[[model_name]] <- out
      } else {
        warning(
          sprintf("[%s] %s预测长度或数值异常，排除该模型。", disease_name, model_name),
          call. = FALSE
        )
      }
    }
  }

  if (length(model_outputs) == 0) {
    warning(sprintf("[%s] 所有候选模型均失败。", disease_name), call. = FALSE)
    next
  }

  disease_results <- bind_rows(
    lapply(names(model_outputs), function(model_name) {
      out <- model_outputs[[model_name]]

      point_metrics <- calculate_metrics(
        actual = ts_valid_raw,
        predicted = out$predicted,
        train_series = ts_train_raw,
        seasonal_period = 12L
      )

      interval_metrics <- calculate_interval_metrics(
        actual = ts_valid_raw,
        lower = out$lower,
        upper = out$upper,
        alpha = 0.05
      )

      data.frame(
        Disease = disease_name,
        Model = model_name,
        RMSE = unname(point_metrics["RMSE"]),
        MAE = unname(point_metrics["MAE"]),
        MAPE_percent = unname(point_metrics["MAPE_percent"]),
        SMAPE_percent = unname(point_metrics["SMAPE_percent"]),
        MASE = unname(point_metrics["MASE"]),
        PICP95 = unname(interval_metrics["PICP95"]),
        MPIW95 = unname(interval_metrics["MPIW95"]),
        IntervalScore95 = unname(interval_metrics["IntervalScore95"]),
        Diagnostic = out$diagnostic,
        stringsAsFactors = FALSE
      )
    })
  )

  # MAE与MASE在同一疾病内包含高度重复的绝对误差信息。
  # 因此MAE保留报告，不与MASE同时进入综合Rank。
disease_results <- disease_results %>%
  arrange(
    ifelse(is.finite(MASE), MASE, Inf),
    RMSE,
    SMAPE_percent,
    Model
  ) %>%
  mutate(
    Selection_Rank = row_number(),
    Is_Best = ifelse(Selection_Rank == 1, "Yes", "") # 直接用 Rank 1 标记，更简洁安全
  )

  best_model_name <- disease_results$Model[1]

  all_eval_results_raw <- bind_rows(all_eval_results_raw, disease_results)

  get_validation <- function(model_name, field) {
    if (model_name %in% names(model_outputs)) {
      return(as.numeric(model_outputs[[model_name]][[field]]))
    }
    rep(NA_real_, h_valid)
  }

  validation_results <- data.frame(
    Disease = disease_name,
    Date = valid_dates,
    Actual = as.numeric(ts_valid_raw),
    SNAIVE = get_validation("SNAIVE", "predicted"),
    ETS = get_validation("ETS", "predicted"),
    SARIMA = get_validation("SARIMA", "predicted"),
    TBATS = get_validation("TBATS", "predicted"),
    BSTS = get_validation("BSTS", "predicted"),
    Hybrid = get_validation("Hybrid", "predicted"),
    Best_Model = best_model_name,
    stringsAsFactors = FALSE
  )

  all_validation_predictions <- bind_rows(
    all_validation_predictions,
    validation_results
  )

  model_storage[[disease_name]] <- list(
    ts_pre_covid_raw = ts_pre_covid_raw,
    best_model = best_model_name,
    model_ranking = disease_results$Model,
    validation_results = disease_results
  )

  message(sprintf(">> [%s] 验证最优模型：%s", disease_name, best_model_name))
}










# ============================================================
# 7. 阶段二：2005-2019全量重训并预测2020-2024反事实基线
# ============================================================
final_forecast_results_raw <- data.frame()
final_model_diagnostics <- data.frame()

for (disease_index in seq_along(disease_list)) {
  disease_name <- disease_list[disease_index]
  if (is.null(model_storage[[disease_name]])) next

  ts_full_raw <- model_storage[[disease_name]]$ts_pre_covid_raw
  ts_full_log <- log1p(ts_full_raw)
  candidate_order <- model_storage[[disease_name]]$model_ranking

  final_obj <- NULL
  model_used <- NA_character_
  fallback_rank <- NA_integer_

  # 若验证第一名在全量重训阶段意外失败，依次回退至下一名。
  for (j in seq_along(candidate_order)) {
    model_try <- candidate_order[j]
    message(
      sprintf("\n>> [%s] 全量重训尝试：%s（验证排名%d）", disease_name, model_try, j)
    )

    out <- fit_forecast_model(
      model_name = model_try,
      train_log = ts_full_log,
      h = h_future,
      seed = global_seed + 10000L + disease_index,
      disease_name = disease_name
    )

    if (!is.null(out) &&
        length(out$predicted) == h_future &&
        length(out$lower) == h_future &&
        length(out$upper) == h_future) {
      final_obj <- out
      model_used <- model_try
      fallback_rank <- j
      break
    }
  }

  if (is.null(final_obj)) {
    warning(sprintf("[%s] 所有验证合格模型在最终重训阶段均失败。", disease_name), call. = FALSE)
    next
  }

  temp_obs <- month_data_model %>%
    filter(
      disease_EN == disease_name,
      Month >= future_start,
      Month <= future_end
    ) %>%
    arrange(Month)

  obs_val <- rep(NA_real_, h_future)
  obs_idx <- match(future_dates, temp_obs$Month)
  ok_obs <- !is.na(obs_idx)
  if (any(ok_obs)) obs_val[ok_obs] <- temp_obs$incidence[obs_idx[ok_obs]]

  future_complete <- sum(is.finite(obs_val)) == h_future

  temp_result <- data.frame(
    Disease = disease_name,
    Date = future_dates,
    Validation_Best_Model = model_storage[[disease_name]]$best_model,
    Best_Model_Used = model_used,
    Final_Model_Rank = fallback_rank,
    Future_Complete = future_complete,
    Observed = obs_val,
    Predicted_Baseline = as.numeric(final_obj$predicted),
    Lower_95 = as.numeric(final_obj$lower),
    Upper_95 = as.numeric(final_obj$upper),
    PI_Method = final_obj$pi_method,
    stringsAsFactors = FALSE
  ) %>%
    mutate(
      Absolute_Deviation = Observed - Predicted_Baseline,
      Relative_Deviation_percent = ifelse(
        Predicted_Baseline > 0,
        Absolute_Deviation / Predicted_Baseline * 100,
        NA_real_
      ),
      Outside_95_PI = case_when(
        is.na(Observed) ~ NA_character_,
        Observed < Lower_95 ~ "Below",
        Observed > Upper_95 ~ "Above",
        TRUE ~ "Within"
      )
    )

  final_forecast_results_raw <- bind_rows(
    final_forecast_results_raw,
    temp_result
  )

  final_model_diagnostics <- bind_rows(
    final_model_diagnostics,
    data.frame(
      Disease = disease_name,
      Validation_Best_Model = model_storage[[disease_name]]$best_model,
      Final_Model_Used = model_used,
      Final_Model_Rank = fallback_rank,
      Diagnostic = final_obj$diagnostic,
      PI_Method = final_obj$pi_method,
      stringsAsFactors = FALSE
    )
  )

  message(sprintf(
    ">> [%s] 最终反事实模型：%s；2020-2024观测完整：%s",
    disease_name, model_used, future_complete
  ))
}


# ============================================================
# 8. 结果整理
# ============================================================
final_forecast_results <- final_forecast_results_raw %>%
  mutate(across(
    c(
      Observed, Predicted_Baseline, Lower_95, Upper_95,
      Absolute_Deviation, Relative_Deviation_percent
    ),
    ~ round(.x, 2)
  ))


# ============================================================
# 10. 模型选择与评价汇总
# ============================================================
library(dplyr)

# 1. 定义层级排序的标准向量
disease_levels_ordered <- c(

  # 第一层级：全国总计 (Overall Total)

  "Total_Class_B_NIDs",
  

  # 第二层级：大类传播途径 (Transmission Routes)
  "Respiratory",
  "Fecal-Oral",
  "Sexual and Blood-borne",
  "Vector-borne",
  "Zoonotic",
  

  # 第三层级：22 种具体单病种 (按传播途径归类排列)

  # 呼吸道传播 (Respiratory)
  "Measles",
  "Meningococcal Meningitis",
  "Pertussis",
  "Pulmonary Tuberculosis",
  "Scarlet Fever",
  
  # 消化道/肠道传播 (Fecal-Oral)
  "Dysentery",
  "Hepatitis A",
  "Hepatitis E",
  "Typhoid and Paratyphoid Fever",
  
  # 血液与性传播 (Sexual and Blood-borne)
  "AIDS",
  "Gonorrhea",
  "Hepatitis B",
  "Hepatitis C",
  "Syphilis",
  
  # 虫媒传播 (Vector-borne)
  "Dengue Fever",
  "Japanese Encephalitis",
  "Malaria",
  
  # 自然疫源及人畜共患病 (Zoonotic)
  "Anthrax",
  "Brucellosis",
  "Hemorrhagic Fever",
  "Leptospirosis",
  "Rabies"
)

# 2. 对原数据框进行因子化并重排
all_eval_results_raw  <- all_eval_results_raw %>%
  mutate(Disease = factor(Disease, levels = disease_levels_ordered)) %>%
  arrange(Disease)

best_lookup <- all_eval_results_raw %>%
  filter(Is_Best == "Yes") %>%
  select(Disease, Best_Model = Model)


# 2. 模型的选择
table_s1_wide <- all_eval_results_raw %>%
  select(Disease, Model, MASE, RMSE) %>%
  pivot_wider(
    names_from = Model,
    values_from = c(MASE, RMSE),
    names_sep = "_"
  ) %>%
  left_join(best_lookup, by = "Disease")

table_s1_wide <- table_s1_wide %>%
  mutate(across(where(is.numeric), ~ sprintf("%.3f", .x)))

##模型的评估




# 11. 成果导出
saveRDS(list(
  month_data_model = month_data_model,
  all_validation_predictions = all_validation_predictions,
  final_forecast_results_raw = final_forecast_results_raw
), output_file("counterfactual_refit.rds"))


write.csv(
  table_s1_wide,
  output_file("model_selection.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

write.csv(
  final_forecast_results,
  output_file("monthly_counterfactual_refit.csv"),
  row.names = FALSE,
  fileEncoding = "UTF-8"
)

