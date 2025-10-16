################################ MODELOS PARA IPC ##############################
############################ AUTO ARIMA ########################################

# --------------- 1. TRAIN Y TEST
ipc_train <- window(IPC_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
ipc_test  <- window(IPC_ts_trimestral_limpia, start = c(2022,1), end = c(2022,2))

#-------------- 2. TRANSFORMACIONES Y GUARDAMOS VALORES NECESARIOS PARA REVERTIR
tsdisplay(ipc_train) # TIENE TENDENCIA, QUITAMOS DIFERENCIANDOLA
tsdisplay(diff(ipc_train)) # todavia tiene tendencia, aplicamos otra diferencia
tsdisplay(diff(diff(ipc_train)))

# aplicamos test
test_estacionaria(diff(diff(ipc_train))) # ya es estacionaria, guardamos

ipc_ts_estacionaria <- diff(diff(ipc_train))

# ------------------- 3. MODELO AUTO ARIMA (sin estacionalidad) 
modelo_auto_IPC <- auto.arima(ipc_ts_estacionaria, seasonal = F, 
                              d = 0, 
                              D = 0)

# miramos si los residuos son ruido blanco
n <- checkresiduals(modelo_auto_IPC) 
if (n$p.value>0.05){
  print("No se rechaza la hipotesis nula (los residuos son ruido blanco)")
} else{
  print("Se rechaza la hipotesis nula")
}

# ----------------- 4. PREDICCIONES
pred_IPC_auto <- forecast(modelo_auto_IPC, 
                          h = length(ipc_test), 
                          level = 90)
autoplot(pred_IPC_auto)
# Extraemos las predicciones del modelo
pred_ipc <- pred_IPC_auto$mean

# ------------------ 5. REVERTIMOS LAS PREDICCIONES
# revertimos la diferencia no estacional 
pred_original <- diffinv(pred_ipc, 
                         differences = 2, 
                         xi = tail(ipc_train,2))

pred_original <- pred_original[-c(1,2)]

# -------------------- 6. CALCULAMOS ACCURACY Y PLOTEAMOS
accuracy(pred_original, ipc_test)
checkresiduals(modelo_auto_IPC)
autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_original, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,2)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo Auto Arima",
    y = "IPC")  +
  theme(legend.position = "none") # no se ajusta bien el modelo


############################## MODELO ARIMA ####################################
# -------------------- 1. ELEGIMOS PARAMETROS
tsdisplay(ipc_ts_estacionaria) 
modelo_IPC_manual <- Arima(ipc_ts_estacionaria, order = c(3,0,0),
                           seasonal= list(order = c(0,1,0),period=4))
summary(modelo_IPC_manual)
checkresiduals(modelo_IPC_manual)

# ------------ 2. PREDICCIONES --------- #
prediccion_IPC_manual <- forecast(modelo_IPC_manual,
                                  h = length(ipc_test), 
                                  level = 90)


#------------- 3. REVERTIMOS -------- #

pred_manual_ori_IPC <- diffinv(prediccion_IPC_manual$mean, 
                         differences = 2, 
                         lag=1,
                         xi = tail(ipc_train,2))

pred_manual_ori_IPC <- pred_manual_ori_IPC[-c(1,2)]

# ------ 4. ACCURACY Y PLOTEAMOS ------ #
accuracy(pred_manual_ori_IPC, ipc_test) #mejores resultados que auto arima


autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_manual_ori_IPC, 
               start=c(2021,3),
               frequency = 4,
               end = c(2022,2)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMA (2,1,1)",
    y = "IPC")  +
  theme(legend.position = "none")


############################### MODELO SARIMA ##################################
# ---------- 1. modelo ---------- #

modelo_IPC_sarima <- auto.arima(ipc_ts_estacionaria, 
                                stepwise = FALSE,
                                approximation = FALSE,
                                seasonal = T)
summary(modelo_IPC_sarima)

# ------------ 2. PREDICCIONES --------- #
prediccion_ipc_sarima <- forecast(modelo_IPC_sarima,
                                  h = length(ipc_test), 
                                  level = 90)

#------------- 3. REVERTIMOS -------- #
# Revertir la diferencia regular
pred_sarima_ori_IPC <- diffinv(prediccion_ipc_sarima$mean,
                               differences = 2,
                               xi = tail(ipc_train,2))

pred_sarima_ori_IPC <- pred_sarima_ori_IPC[-c(1:2)]

# ------ 4. ACCURACY Y PLOTEAMOS ------ #
accuracy(pred_sarima_ori_IPC, ipc_test) #mejores resultados que auto arima
checkresiduals(modelo_IPC_sarima)

autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_sarima_ori_IPC, 
               start=c(2021,3),
               frequency = 4,
               end = c(2022,2)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo SARIMA",
    y = "PIB")  +
  theme(legend.position = "none")



############################ COMPARACION MODELOS ###############################
# ------------------- TABLA COMPARATIVA
accuracy_auto_arima <- accuracy(pred_original, ipc_test)
accuracy_arima <- accuracy(pred_manual_ori_IPC, ipc_test)
accuracy_sarima <- accuracy(pred_sarima_ori_IPC, ipc_test)

tabla_comparativa_ipc <- rbind(accuracy_auto_arima,
                               accuracy_arima,
                               accuracy_sarima)

rownames(tabla_comparativa_ipc) <- c("Modelo auto arima (3,0,0)",
                                     "Modelo Arima (3,0,0)(0,1,0)[4]",
                                     "Modelo Sarima(0,0,2)(2,0,0)[4]")
# vamos a añadir también los coeficientes AICc y BIC de cada modelo
modelo_auto_IPC
modelo_IPC_manual
modelo_IPC_sarima

AICc_ipc <- c(93.32,96.85, 89.73)
BIC_ipc <- c(98.66,101.57,96.04)
tabla_comparativa_ipc <- cbind(tabla_comparativa_ipc,AICc_ipc,BIC_ipc)



########################### CROSS VALIDATION ###################################
#-------------------------------------------------------------------------------
#                                AUTO ARIMA
# ------------------------------------------------------------------------------
f_auto_arima <- function(y, h) {
  fit <- auto.arima(y)
  forecast(fit, h = h)
}

# Validación cruzada 2 pasos adelante

cv_auto_forecast <- forecast(f_arima(ipc_ts_estacionaria, h = 2))  # dos trimestres adelante
cv_auto_forecast$mean

# Revertir predicciones
cv_predi_auto <- cv_auto_forecast$mean
cv_predi_auto <- diffinv(cv_predi_auto,
                          differences = 2,
                          xi = tail(ipc_train,2))

cv_predi_auto <- cv_predi_auto[-c(1:2)]

# calculamos accuracy
accuracy(ipc_test,cv_predi_auto)


# graficamos
autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(cv_predi_auto, 
               start=c(2021,3),
               frequency = 4,
               end = c(2022,2)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con cross validation",
    y = "PIB")  +
  theme(legend.position = "none")


#-------------------------------------------------------------------------------
#                             ARIMA (mismos parametros)
# ------------------------------------------------------------------------------
fit_diff <- Arima(ipc_ts_estacionaria, order = c(3,0,0),
                  seasonal= list(order = c(0,1,0),period=4))


# Validación cruzada 2 pasos adelante

cv_forecast_arima <- forecast(fit_diff,h=2)  # dos trimestres adelante
cv_forecast_arima$mean

# Revertir predicciones
predicciones_cross_validation <- pred_diff$mean
predicciones_cross_validation <- diffinv(predicciones_cross_validation,
                                         differences = 2,
                                         xi = tail(ipc_train,2))

predicciones_cross_validation <- predicciones_cross_validation[-c(1:2)]

# calculamos accuracy
accuracy(ipc_test,predicciones_cross_validation)


# graficamos
autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(predicciones_cross_validation, 
               start=c(2021,3),
               frequency = 4,
               end = c(2022,2)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con cross validation",
    y = "PIB")  +
  theme(legend.position = "none")



f_auto_arima <- function(y, h) {
  fit <- forecast::auto.arima(y)
  pred <- forecast::forecast(fit, h = h)
  return(pred$mean)
}



cv_auto <- tsCV(ipc_ts_estacionaria,f_auto_arima,h=2)
Errorh<-apply(cv_auto,2,mean,na.rm=T)








############################### MODELO ARIMAX ##################################
# ------------------------------------------------------------------------------
#                       cargamos variables exogenas:
# ------------------------------------------------------------------------------
money_supply_ts_trimestral_limpia <- readRDS("DatosTransformados\\money_supply_ts_trimestral_limpia.rds")
stock_market_ts_trimestral_limpia <- readRDS("DatosTransformados\\stock_market_ts_trimestral_limpia.rds")
unempoloyment_ts_trimestral_limpia <- readRDS("DatosTransformados\\unempoloyment_ts_trimestral_limpia.rds")

# ------------------------------------------------------------------------------
#                         train/test igual que ipc
# ------------------------------------------------------------------------------
ms_train <- window(money_supply_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
ms_test  <- window(money_supply_ts_trimestral_limpia, start = c(2022,1), end = c(2022,2))

st_m_train <- window(stock_market_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
st_m_test  <- window(stock_market_ts_trimestral_limpia, start = c(2022,1), end = c(2022,2))

un_train <- window(unempoloyment_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
un_test  <- window(unempoloyment_ts_trimestral_limpia, start = c(2022,1), end = c(2022,2))

# ------------------------------------------------------------------------------
#                         convertimos estacionaria
# ------------------------------------------------------------------------------
# 1. money supply
tsdisplay(money_supply_ts_trimestral_limpia) # alta tendencia, no tiene varianza ni estacionalidad
autoplot(decompose(money_supply_ts_trimestral_limpia)) # no tiene estacionalidad
var(decompose(money_supply_ts_trimestral_limpia)$seasonal) / var(decompose(money_supply_ts_trimestral_limpia)$x)
# 3.213563e-06 valor muy bajo --> indica que no tiene apenas estacionalidad

# diferenciamos para quitarle la tendencia
tsdisplay(diff(money_supply_ts_trimestral_limpia)) # aun tiene tendencia
tsdisplay(diff(diff(money_supply_ts_trimestral_limpia))) # observamos que apenas tiene tendencia
autoplot(decompose(diff(diff(money_supply_ts_trimestral_limpia))))

# pasamos el test
test_estacionaria(diff(diff(money_supply_ts_trimestral_limpia))) #pasa el test








