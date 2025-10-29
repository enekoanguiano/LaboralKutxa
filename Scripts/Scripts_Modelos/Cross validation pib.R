################################ CROSS VALIDATION ##############################
# Parámetros
h <- 1 # pasos a predecir
train_size <- 20 # tamaño inicial del train
n <- length(PIB_ts_trimestral_limpia) # longitud de la serie

# Crear vectores para almacenar predicciones
pred_sarima_cv <- rep(NA, n - train_size)
pred_arima_manual_cv <- rep(NA, n - train_size)
pred_autoarima_cv <- rep(NA, n - train_size)
pred_arimax_auto_cv <- rep(NA, n - train_size)
pred_arimax_manual_cv  <- rep(NA, n - train_size)
pred_vars_cv <- rep(NA,n-train_size)

# Rolling forecast cross-validation
for (i in train_size:(n - 1)) {
  
  # Serie hasta el punto i
  train_PIB_cv <- window(PIB_ts_trimestral_limpia, end = time(PIB_ts_trimestral_limpia)[i])
  train_MS_cv  <- window(money_supply_ts_trimestral_limpia, end = time(money_supply_ts_trimestral_limpia)[i])
  train_SM_cv <- window(stock_market_ts_trimestral_limpia, end = time(stock_market_ts_trimestral_limpia)[i])
  train_UN_cv <- window(unempoloyment_ts_trimestral_limpia, end = time(unempoloyment_ts_trimestral_limpia)[i])
  
  # Exógenas para el siguiente paso
  next_MS <- money_supply_ts_trimestral_limpia[i + 1]
  next_SM <- stock_market_ts_trimestral_limpia[i + 1]
  next_UN <- unempoloyment_ts_trimestral_limpia[i + 1]
  
  X_train_cv <- as.matrix(cbind(train_MS_cv,train_SM_cv,train_UN_cv))
  X_next_cv  <- matrix(next_MS,next_SM,next_UN)
  
  # --- ARIMA manual ---
  y_train_trans <- diff(diff(log(train_PIB_cv), lag = 4))  # misma transformación que usaste
  
  fit_manual <- try(
    arima(
      y_train_trans,
      order = c(1, 0, 0),
      seasonal = list(order = c(0, 0, 0), period = 4)
    ),
    silent = TRUE
  )
  
  if (!inherits(fit_manual, "try-error")) {
    fc_manual <- forecast(fit_manual, h = h)
    
    # Recuperar últimas observaciones logarítmicas (para revertir la diferencia doble)
    last_vals <- log(tail(train_PIB_cv, 5))  # 4 lags estacionales + 1 regular
    
    # Revertir la doble diferencia: primero la regular, luego la estacional
    pred_inv <- diffinv(
      diffinv(fc_manual$mean, lag = 4, differences = 1, xi = last_vals[1:4]),
      differences = 1,
      xi = last_vals[5]
    )
    
    pred_arima_manual_cv[i - train_size + 1] <- exp(pred_inv[h])  # volver a nivel original
  }
  
  # --- SARIMA ---
  fit_sarima <- auto.arima(train_PIB_cv, seasonal = TRUE, lambda = 0)
  pred_sarima_cv[i - train_size + 1] <- as.numeric(forecast(fit_sarima, h = h)$mean)
  
  # --- AUTO.ARIMA ---
  fit_auto <- auto.arima(train_PIB_cv, seasonal = FALSE, lambda = 0)
  pred_autoarima_cv[i - train_size + 1] <- as.numeric(forecast(fit_auto, h = h)$mean)
  
  # --- ARIMAX (auto.arima) ---
  fit_arimax_auto <- try(
    auto.arima(
      train_PIB_cv,
      xreg = X_train_cv,
      lambda = 0,
      seasonal = FALSE,
      stepwise = FALSE,
      approximation = TRUE
    ),
    silent = TRUE
  )
  
  if (!inherits(fit_arimax_auto, "try-error")) {
    fc_arimax_auto <- forecast(fit_arimax_auto, xreg = X_next_cv, h = h, biasadj = TRUE)
    pred_arimax_auto_cv[i - train_size + 1] <- as.numeric(fc_arimax_auto$mean)
  }
  
  # --- ARIMAX manual ---
  train_PIB_log_cv <- log(train_PIB_cv)
  train_PIB_est_cv <- diff(diff(train_PIB_log_cv, lag = 4))
  train_MS_est_cv  <- diff(diff(train_MS_cv, lag = 4))
  
  X_train_est_cv <- as.matrix(train_MS_est_cv)
  X_next_est_cv  <- matrix(tail(diff(diff(train_MS_cv, lag = 4)), 1), nrow = 1)
  
  fit_arimax_manual <- try(
    arima(train_PIB_est_cv, order = c(1, 0, 0), xreg = X_train_est_cv),
    silent = TRUE
  )
  
  if (!inherits(fit_arimax_manual, "try-error")) {
    fc_arimax_manual <- predict(fit_arimax_manual, n.ahead = h, newxreg = X_next_est_cv)
    
    last_vals_log_cv <- log(tail(train_PIB_cv, 5))
    
    pred_log_inv_cv <- diffinv(
      diffinv(fc_arimax_manual$pred, lag = 4, differences = 1, xi = last_vals_log_cv[1:4]),
      differences = 1,
      xi = last_vals_log_cv[5]
    )
    
    pred_arimax_manual_cv[i - train_size + 1] <- exp(pred_log_inv_cv[h])
  }
}


# Calcular errores
actual_cv <- window(PIB_sinO, start = time(PIB_sinO)[train_size + 1])
errors_arima_manual_cv  <- actual_cv - pred_arima_manual_cv
errors_sarima_cv <- actual_cv - pred_sarima_cv
errors_sarima_manual_cv <- actual_cv - pred_sarima_manual_cv
errors_autoarima_cv <- actual_cv - pred_autoarima_cv
errors_arimax_auto_cv <- actual_cv - pred_arimax_auto_cv
errors_arimax_manual_cv <- actual_cv - pred_arimax_manual_cv

# Función de métricas
metrics <- function(errors, actual) {
  rmse <- sqrt(mean(errors^2, na.rm = TRUE))
  mae <- mean(abs(errors), na.rm = TRUE)
  mape <- mean(abs(errors / actual), na.rm = TRUE) * 100
  return(c(RMSE = rmse, MAE = mae, MAPE = mape))
}

metrics_arima_manual_cv  <- metrics(errors_arima_manual_cv, actual_cv)
metrics_sarima_cv <- metrics(errors_sarima_cv, actual_cv)
metrics_sarima_manual_cv <- metrics(errors_sarima_manual_cv, actual_cv)
metrics_autoarima_cv <- metrics(errors_autoarima_cv, actual_cv)
metrics_arimax_auto_cv <- metrics(errors_arimax_auto_cv, actual_cv)
metrics_arimax_manual_cv <- metrics(errors_arimax_manual_cv, actual_cv)

# Tabla comparativa CV
df_metrics_cv <- data.frame(
  Modelo = c("ARIMA_manual_CV", "SARIMA_auto_CV", "SARIMA_manual_CV", "AUTO.ARIMA_CV",
             "ARIMAX_auto_CV", "ARIMAX_manual_CV"),
  RMSE = c(metrics_arima_manual_cv["RMSE"], metrics_sarima_cv["RMSE"], metrics(metrics_sarima_manual_cv, actual_cv)["RMSE"],
           metrics_autoarima_cv["RMSE"], metrics_arimax_auto_cv["RMSE"], metrics_arimax_manual_cv["RMSE"]),
  MAE = c(metrics_arima_manual_cv["MAE"], metrics_sarima_cv["MAE"], metrics(metrics_sarima_manual_cv, actual_cv)["MAE"],
          metrics_autoarima_cv["MAE"], metrics_arimax_auto_cv["MAE"], metrics_arimax_manual_cv["MAE"]),
  MAPE = c(metrics_arima_manual_cv["MAPE"], metrics_sarima_cv["MAPE"], metrics(metrics_sarima_manual_cv, actual_cv)["MAPE"],
           metrics_autoarima_cv["MAPE"], metrics_arimax_auto_cv["MAPE"], metrics_arimax_manual_cv["MAPE"])
)

print(df_metrics_cv)