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
f_autoarima <- function(x, h) {
  forecast::forecast(forecast::auto.arima(x, 
                                          seasonal = F,
                                          d=0, D=0),
                     h = h)
}

errores_auto <- forecast::tsCV(ipc_ts_estacionaria, 
                               f_autoarima,
                               h = 2)

rmse_auto <- apply(errores_auto,2,mean,na.rm=T)
rmse_auto <- abs(rmse_auto)
rmse_auto

# graficamos
df_rmse <- data.frame(
  Horizonte = 1:2,
  RMSE = rmse_auto
)

# dev.off()
ggplot(df_rmse, aes(x = Horizonte, y = RMSE)) +
  geom_line(color = "blue") +
  geom_point(size = 3, color = "blue") +
  labs(title = "Error según avanza el horizonte de predicción",
       x = "Horizonte (h)",
       y = "RMSE") +
  theme_minimal()


#-------------------------------------------------------------------------------
#                                ARIMA (mismos parametros)
# ------------------------------------------------------------------------------
f_arima <- function(x, h) {
  forecast::forecast(forecast::arima(x, order = c(3,0,0),
                                     seasonal= list(order = c(0,1,0),
                                                    period=4)), h = h)
}

errores_arima <- forecast::tsCV(ipc_ts_estacionaria, 
                               f_arima,
                               h = 2,
                               initial = 20)

rmse_arima <- apply(errores_arima,2,mean,na.rm=T)
rmse_arima <- abs(errores_arima)
rmse_arima

# graficamos
df_rmse_arima <- data.frame(
  Horizonte = 1:2,
  RMSE = rmse_arima
)

# dev.off()
ggplot(df_rmse_arima, aes(x = Horizonte, y = RMSE)) +
  geom_line(color = "blue") +
  geom_point(size = 3, color = "blue") +
  labs(title = "Error según avanza el horizonte de predicción",
       x = "Horizonte (h)",
       y = "RMSE") +
  theme_minimal()


#-------------------------------------------------------------------------------
#                                 SARIMA
# ------------------------------------------------------------------------------
f_sarima <- function(x, h) {
  forecast::forecast(forecast::auto.arima(x,
                                          stepwise = FALSE,
                                          approximation = FALSE,
                                          seasonal = T),
                     h = h)
}

errores_sarima <- forecast::tsCV(ipc_ts_estacionaria, 
                               f_sarima,
                               h = 2)

rmse_sarima <- apply(errores_sarima,2,mean,na.rm=T)
rmse_sarima <- abs(rmse_sarima)
rmse_sarima

# graficamos
df_rmse <- data.frame(
  Horizonte = 1:2,
  RMSE = rmse_sarima
)

# dev.off()
ggplot(df_rmse, aes(x = Horizonte, y = RMSE)) +
  geom_line(color = "blue") +
  geom_point(size = 3, color = "blue") +
  labs(title = "Error según avanza el horizonte de predicción",
       x = "Horizonte (h)",
       y = "RMSE") +
  theme_minimal()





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

st_m_train <- window(stock_market_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
st_m_test  <- window(stock_market_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))

ms_train <- window(money_supply_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
ms_test  <- window(money_supply_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))

un_train <- window(unempoloyment_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
un_test  <- window(unempoloyment_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))


# ------------------------------------------------------------------------------
#                         convertimos estacionaria
# ------------------------------------------------------------------------------
# 1. stock market
tsdisplay(st_m_train) # sobre todo tiene tendencia
autoplot(decompose(st_m_train)) # no tiene estacionalidad fuerte
var(decompose(st_m_train)$seasonal) / var(decompose(st_m_train)$x)
# 0.002496544 valor muy bajo --> indica que no tiene apenas estacionalidad

# diferenciamos para quitarle la tendencia
tsdisplay(diff(st_m_train)) # aun tiene tendencia
tsdisplay(diff(diff(st_m_train))) # observamos que apenas tiene tendencia
autoplot(decompose(diff(diff(st_m_train))))
# probamos con logaritmo para quitarle la varianza
tsdisplay(diff(log(st_m_train)))
tsdisplay(diff(diff(log(st_m_train)))) # asi quitamos la tendencia y la varianza pero con una diferencia es suficiente

# pasamos el test
test_estacionaria(diff(log(st_m_train))) #pasa los tres tests
# guardamos
st_train_estacionaria <- diff(log(st_m_train))

# 2. MONEY SUPPLY
tsdisplay(ms_train) # alta tendencia, no parece tener ni estacionalidad ni varianza
autoplot(decompose(ms_train)) # no tiene estacionalidad 
var(decompose(ms_train)$seasonal) / var(decompose(ms_train)$x)
#  7.40374e-05 valor muy bajo --> indica que no tiene apenas estacionalidad

# diferenciamos para quitarle la tendencia
tsdisplay(diff(ms_train)) # aun tiene tendencia pero vemos que tambien tiene estacionalidad al diferenciarlo 
tsdisplay(diff(ms_train,lag=4))
tsdisplay(diff(diff(ms_train,lag=4))) # observamos que apenas tiene tendencia y se ha conseguido obtener ruido blanco


# pasamos el test
test_estacionaria(diff(diff(ms_train,lag=4))) #pasa dos tests
# guardamos
ms_train_estacionaria <- diff(diff(ms_train,lag=4))

# UNEMPLOYMENT RATE
tsdisplay(un_train)
autoplot(decompose(un_train)) # alta estacionalidad y tendencia al final
var(decompose(un_train)$seasonal) / var(decompose(un_train)$x)
# 0.2150897 valor alto, tiene estacionalidad en lag = 4

# quitamos estacionalidad
gglagplot(un_train)
gglagplot(diff(un_train)) # lag = 4
tsdisplay(diff(un_train,lag=4)) # le hemos quitado la estacionalidad

# probamos diferenciando
tsdisplay(diff(diff(un_train,lag=4))) # no hay mejora y no pasa el test estacionario
test_estacionaria(diff(diff(un_train,lag=4)))

# pasamos test
test_estacionaria(diff(un_train,lag=4)) # pasa dos tests

# guardamos
un_train_estacionario <- diff(un_train,lag=4)

# ------------------------------------------------------------------------------
#                         juntamos en un data frame
# ------------------------------------------------------------------------------
# train
variables_exo_train <- cbind(st_train_estacionaria,
                             ms_train_estacionaria,
                             un_train_estacionario)

# se quitan los valores que se han perdido por las diferencias aplicadas
variables_exo_train <- na.omit(variables_exo_train)
start(variables_exo_train)
start(pib_ts_2_train)


# test
variables_exo_test <- cbind(st_m_test,
                            ms_test,
                            un_test)

variables_exo_test[2,1] <- 61
variables_exo_test[2,2] <- 625

# ------------------------------------------------------------------------------
#                         creamos modelo arimax
# ------------------------------------------------------------------------------
arimax_ipc <- auto.arima(ipc_ts_estacionaria_arimax, xreg = variables_exo_train)
forecast_ipc_arimax<- forecast(arimax_ipc, 
                               xreg= variables_exo_test,
                               h = length(ipc_test), 
                               level = 90)

forecast_ipc_arimax$mean
checkresiduals(arimax_ipc)

