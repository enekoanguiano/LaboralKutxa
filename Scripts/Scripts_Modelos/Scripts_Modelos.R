# 1. CARGAMOS LIBRERIAS: 

# STOCK MARKET INDEX MES 9


library(lubridate)
library(dplyr)
library(ggplot2)
library(zoo)
library(stringr)
library(fpp2)
library(readxl)     
library(gridExtra) 
library(tseries)

# 2. CARGAMOS LAS SERIES TEMPORALES
setwd(".\\Datos")

PIB_ts_trimestral_limpia <- readRDS("DatosTransformados\\PIB_ts_trimestral_limpia.rds")
IPC_ts_trimestral_limpia <- readRDS("DatosTransformados\\IPC_ts_trimestral_limpia.rds")
money_supply_ts_trimestral_limpia <- readRDS("DatosTransformados\\money_supply_ts_trimestral_limpia.rds")
stock_market_ts_trimestral_limpia <- readRDS("DatosTransformados\\stock_market_ts_trimestral_limpia.rds")
unempoloyment_ts_trimestral_limpia <- readRDS("DatosTransformados\\unempoloyment_ts_trimestral_limpia.rds")


########################### CONVERTIR ESTACIONARIA #############################

# CREAMOS FUNCIÓN PARA SABER SI SON O NO ESTACIONARIAS Y APLICARLO 
# DESPUÉS DE QUITARLE VARIANZA, ESTACIONALIDAD Y TENDENCIA:

test_estacionaria <- function(serie_temporal){
  adftest <- adf.test(serie_temporal)
  if (adftest$p.value < 0.05) {print("serie estacionaria segun ADF TEST")
  } else {
    print("serie NO estacionaria segun ADF TEST")
  }
  kpsstest <- kpss.test(serie_temporal)
  if (kpsstest$p.value < 0.05) {print("serie NO estacionaria segun el TEST KPSS")
  } else {
    print("serie estacionaria segun el TEST KPSS")
  }
  LBtest <- Box.test(serie_temporal, lag = 10, type="Ljung")
  if (LBtest$p.value< 0.05) {print("correlacion segun el LBTEST")
  } else {
    print("ausencia de correlacion segun LBTEST")
  }
}

################################ TRAIN Y TEST ##################################
# primero dividimos train y test y es train lo que convertimos en estacionaria
# y test lo dejamos con las unidades originales
PIB_train <- window(PIB_ts_trimestral_limpia, start = c(1998,1), end = c(2021,2))
PIB_test  <- window(PIB_ts_trimestral_limpia, start = c(2021,3), end = c(2022,2))


# --- APLICAMOS LOG Y DIFERENCIAMOS PARA QUITAR TENDENCIA, ESTACIONALIDAD Y VARIANZA
# ---------------------------------- PIB --> con log
# 1. serie sin estacionar
tsdisplay(PIB_train) # parece tener varianza porque las fluctuaciones van aumentando mientras que el tiempo avanza

# 2. varianza
tsdisplay(log(PIB_train)) # quitamos varianza

# 3. tendencia --> diferenciando 
tsdisplay(diff(log(PIB_train))) # parece tener estacionalidad

# 4. estacionalidad --> miramos los lag
gglagplot(diff(log(PIB_train),lag=10)) # un lag=4 
tsdisplay(decompose(PIB_train)$seasonal) # confirmamos lag = 4
tsdisplay(diff(log(PIB_train), lag = 4))
# probamos diferenciando de nuevo
tsdisplay(diff(diff(log(PIB_train), lag = 4))) 

# 5. guardamos la serie estacionaria:
pib_ts_est <- diff(diff(log(PIB_train),lag=4)) # lag = 4 porque parece que tiene estacionalidad --> DIFERENCIAMOS CON EL ULTIMO PICO 4 TIEMPOS MÁS ATRÁS

# 6. APLICAMOS TEST: 
test_estacionaria(pib_ts_est) 

# 7. modelo auto arima para comparar con box cox: 
modelo_PIB <- auto.arima(pib_ts_est) #AIC=-509.42   AICc=-509.14   BIC=-501.96
checkresiduals(modelo_PIB)  # p-value = 0.2643

# ----------------------------------- PIB --> con box.cox
# 1. varianza --> con box.cox
lamda <- BoxCox.lambda(PIB_train)
pib_boxcox <- BoxCox(PIB_train,lamda)
tsdisplay(PIB_train)
tsdisplay(pib_boxcox) # ha quitado la varianza

# 2. tendencia --> diff
tsdisplay(diff(pib_boxcox))

# 3. miramos lag --> estacionalidad
gglagplot(diff(pib_boxcox,lag=10)) # lag = 4
tsdisplay(decompose(pib_boxcox)$seasonal) # lag = 4
tsdisplay(diff(diff(pib_boxcox, lag = 4))) # con segunda diferencia quitamos tendencia

# 4. guardamos
pib_ts_2 <- diff(diff(pib_boxcox, lag = 4))

# 5. aplicamos test
test_estacionaria(pib_ts_2)

# 6. modelo auto arima para comparar con box cox: 
modelo_PIB_2 <- auto.arima(pib_ts_2) #AIC=-1208.09   AICc=-1207.8   BIC=-1200.62
checkresiduals(modelo_PIB_2)  # p-value = 0.4127

# ---------- COMPARANDO LOS MODELOS SALE MEJOR CON BOX COX --> ELEGIMOS PIB_TS_2

# ---------------------------- IPC
# DIVIDIMOS TRAIN Y TEST !!!!!!!!!!
ipc_train <- window(IPC_ts_trimestral_limpia, start = c(1998,1), end = c(2021,2))
ipc_test  <- window(IPC_ts_trimestral_limpia, start = c(2021,3), end = c(2022,2))

# 1. SERIE NO ESTACIONARIA
tsdisplay(ipc_train) 

# 2. VARIANZA --> BOX COX
BoxCox.lambda(ipc_train) #  -0.9999242
tsdisplay(BoxCox(ipc_train,-0.9999242)) # no tiene varianza --> no aplicamos boxcox

# 3. TENDENCIA --> DIF
tsdisplay(diff(ipc_train)) # parece tener estacionalidad en lag = 4

# 4. ESTACIONALIDAD --> LAG
tsdisplay(decompose(diff(ipc_train))$seasonal) #lag 4 o 2
gglagplot(diff(ipc_train),lag=10) # lag = 4 o lag 2
tsdisplay(diff(ipc_train),lag=4)
tsdisplay(diff(diff(ipc_train),lag=2)) 

# 5. GUARDAMOS Y APLICAMOS TEST
ipc_ts_estacionaria <- diff(ipc_train,lag = 4) # con una unica diferencia es suficiente
test_estacionaria(ipc_ts_estacionaria)

# 6. MODELO AUTO ARIMA 
modelo_IPC_auto_arima <- auto.arima(ipc_ts_estacionaria) #AIC=154.61   AICc=155.33   BIC=167.11
checkresiduals(modelo_IPC_auto_arima) # p-value = 0.2286

# ------------- CONVERTIMOS ESTACIONARIAS LAS VARIABLES EXOGENAS ------------- #

# MONEY_SUPPLY: 
# 1. varianza
tsdisplay(money_supply_ts_trimestral_limpia) # tendencia sobretodo
tsdisplay(log(money_supply_ts_trimestral_limpia))

# 2. tendencia --> diff
tsdisplay(diff(log(money_supply_ts_trimestral_limpia)))

# 3. estacionalidad --> lag
tsdisplay(decompose(diff(log(money_supply_ts_trimestral_limpia)))$seasonal)
gglagplot(diff(log(money_supply_ts_trimestral_limpia)),lag=10) # lag = 2
tsdisplay(diff(log(money_supply_ts_trimestral_limpia),lag=2)) #
tsdisplay(diff(diff(log(money_supply_ts_trimestral_limpia),lag=2)))

# 4. aplicamos test y guardamos
money_supply_ts_est <- diff(diff(log(money_supply_ts_trimestral_limpia),lag=2))
test_estacionaria(money_supply_ts_est)

# 5. auto arima
modelo_ms_auto <- auto.arima(money_supply_ts_est) #AIC=-840.16   AICc=-840.12   BIC=-837.54
checkresiduals(modelo_ms_auto) #  p-value = 0.00205


# STOCK MARKET: 
tsdisplay(stock_market_ts_trimestral_limpia)

# 1. varianza
tsdisplay(log(stock_market_ts_trimestral_limpia))


# 2. tendencia --> diff
tsdisplay(diff(log(stock_market_ts_trimestral_limpia))) 

# 3. estacionalidad --> lag
tsdisplay(decompose(diff(log(stock_market_ts_trimestral_limpia)))$seasonal)
gglagplot(diff(log(stock_market_ts_trimestral_limpia)),lag=10)
# no parece tener estacionadliad --> los intervalos de confianza incluyen 0 

# 4. aplicamos test
sm_st_estacionaraia <- diff(log(stock_market_ts_trimestral_limpia))
test_estacionaria(sm_st_estacionaraia) # ESTACIONARIA

# 5. auto.arima()
modelo_sm_auto <- auto.arima(sm_st_estacionaraia) # AIC=-343.99   AICc=-343.75   BIC=-336.06
checkresiduals(modelo_sm_auto) # p-value = 0.8311


# UNEMPLOYMENT RATE
tsdisplay(unempoloyment_ts_trimestral_limpia)

# 1. varianza
tsdisplay(log(unempoloyment_ts_trimestral_limpia))

# 2. tendencia --> diff
tsdisplay(diff(log(unempoloyment_ts_trimestral_limpia))) #lag claro en lag = 4

# 3. estacionalidad --> lag = 4
gglagplot(diff(log(unempoloyment_ts_trimestral_limpia)), lag = 10) # lag = 4
tsdisplay(decompose(diff(log(unempoloyment_ts_trimestral_limpia)))$seasonal) # lag = 4
tsdisplay(diff(log(unempoloyment_ts_trimestral_limpia), lag = 4))

# 4. aplicamos otra diferencia 
tsdisplay(diff(diff(log(unempoloyment_ts_trimestral_limpia), lag = 4))) #ahora ya parece estacionaria

# 5. test estacionaria y guardamos
unemp_ts_estacionaria <- diff(diff(log(unempoloyment_ts_trimestral_limpia), lag = 4))
test_estacionaria(unemp_ts_estacionaria) # estacionaria

# 6. auto arima
modelo_unemp_auto <- auto.arima(unemp_ts_estacionaria) #AIC=-362.19   AICc=-361.01   BIC=-343.75
checkresiduals(modelo_unemp_auto) #  p-value = 0.2267


################################# MODELOS PIB ##################################
# PRIMERO HACEMOS LAS TRANSFORMACIONES PARA GUARDAR Y PODER REVERTIR DESPUES DE MODELAR:
# ------ (ELEGIMOS LA SERIE ESTACIONARIA CON BOX.COX)

# --- 1. Transformación Box-Cox ---
lamda <- BoxCox.lambda(PIB_train)
PIB_boxcox <- BoxCox(PIB_train, lamda)

# --- 2. Diferencias ---
PIB_diff4 <- diff(PIB_boxcox, lag = 4)      # diferencia estacional
PIB_ts_est_2 <- diff(PIB_diff4, lag = 1)    # diferencia regular

# --- 3. Guardar valores necesarios para revertir ---
ultimo_valor_dif_pib <- tail(PIB_diff4, 1)     # último valor antes de diff regular
ultimos_4_valores_pib <- tail(PIB_boxcox, 4)   # últimos 4 antes de diff estacional

# --- 5. Modelo ARIMA (sin estacionalidad, sin diferenciar internamente) ---
modelo_auto_PIB <- auto.arima(
  PIB_train,
  seasonal = FALSE,
  d = 0,
  D = 0, # para que no vuelva a diferenciar
  stepwise = FALSE,
  approximation = FALSE
)

summary(modelo_auto_PIB)

# --- 6. Pronóstico ---
pred_PIB_auto <- forecast(modelo_auto_PIB, h = length(PIB_test), level = 90)
autoplot(pred_PIB_auto)

# --- 7. Revertir transformaciones manualmente ---
# (1) Revertir la diferencia regular
pred_PIB_diff4 <- diffinv(
  pred_PIB_auto$mean,
  lag = 1,
  xi = as.numeric(ultimo_valor_dif_pib)
)

# (2) Revertir la diferencia estacional
pred_PIB_boxcox <- diffinv(
  pred_PIB_diff4,
  lag = 4,
  xi = as.numeric(ultimos_4_valores_pib)
)

# ⚠️ Ajustar longitud (sobran observaciones iniciales por diffinv)
pred_PIB_boxcox <- tail(pred_PIB_boxcox, length(PIB_test))

# (3) Revertir Box-Cox
pred_PIB_original <- InvBoxCox(pred_PIB_boxcox, lamda)

# --- 8. Calcular accuracy ---
# para calcular accuracy tienen que estar en la misma escala y en este caso, no lo
# estan porque pib_test es estacionaria (aplicando las diferencias) pero las predicciones
# las hemos revertido --> calculamos el accuracy con el PIb test original, sin estacionaria
accuracy_PIB_autoarima <- accuracy(pred_PIB_original, PIB_test)

print(accuracy_PIB_autoarima)

# --- 9. Diagnóstico de residuos ---
checkresiduals(pred_PIB_auto)


##### PARA EL INFORME: 
# El modelo ARIMA(5,0,2) sin componente estacional, ajustado sobre la serie estacionaria obtenida mediante transformaciones Box-Cox y diferenciaciones, presenta un MAPE de aproximadamente 23 %.
# Esto indica un error promedio moderado en la predicción del PIB. Sin embargo, el valor de Theil’s U > 1 sugiere que el modelo no supera al pronóstico ingenuo, probablemente debido a la omisión del componente estacional y a la sensibilidad del modelo ante choques estructurales.
# La ligera autocorrelación residual (ACF1 ≈ 0.21) confirma que aún quedan patrones temporales no capturados.

# ------ 4. JUNTAMOS TRAIN/TEST Y GRAFICAMOS ----- #
ts_final_PIB_arima <- ts(c(PIB_train, pred_PIB_original), frequency = 4, start = start(PIB_train))
autoplot(ts_final_PIB_arima)


################################ MODELO ARIMA MANUALMENTE ######################
#   ---------- 1. ARIMA(2,0,0)
tsdisplay(PIB_train)
modelo_PIB_manual <- Arima(PIB_train, order = c(2,0,0))
summary(modelo_PIB_manual)
checkresiduals(modelo_PIB_manual)

# ------------ 2. PREDICCIONES --------- #
prediccion_PIB_manual <- forecast(modelo_PIB_manual, h = length(PIB_test), level = 90)


#------------- 3. revertimos y accuracy -------- #
# Revertir la diferencia regular
pred_PIB_diff4_manual <- diffinv(prediccion_PIB_manual$mean,
                                 lag = 1,
                                 xi = ultimo_valor_dif_pib)

# Revertir la diferencia estacional
pred_PIB_boxcox_manual <- diffinv(pred_PIB_diff4_manual,
                                  lag = 4,
                                  xi = ultimos_4_valores_pib)

# Revertir la transformación Box-Cox
pred_PIB_manual <- InvBoxCox(pred_PIB_boxcox_manual, lamda)

# ------ 4. JUNTAMOS TRAIN/TEST Y GRAFICAMOS ----- #
ts_final_PIB_manual <- ts(c(PIB_train, pred_PIB_manual), frequency = 4, start = start(PIB_train))
autoplot(ts_final_PIB_arima)

#----- CALCULAMOS ACCURACY ------ #
accuracy(pred_PIB_manual [6:9], PIB_test_unidades_ori)
accuracy(prediccion_PIB_manual,PIB_test)



############################ MODELO SARIMA (CON ESTACIONALIDAD) ################
# ---------- 1. modelo ---------- #
modelo_PIB_sarima <- auto.arima(PIB_train, seasonal = T)
summary(modelo_PIB_sarima)

# ------------ 2. PREDICCIONES --------- #
prediccion_PIB_sarima <- forecast(modelo_PIB_sarima, h = length(PIB_test), level = 90)


#------------- 3. revertimos y accuracy -------- #
# Revertir la diferencia regular
pred_PIB_diff4_sarima <- diffinv(prediccion_PIB_sarima$mean,
                                 lag = 1,
                                 xi = ultimo_valor_dif_pib)

# Revertir la diferencia estacional
pred_PIB_boxcox_sarima <- diffinv(pred_PIB_diff4_sarima,
                                  lag = 4,
                                  xi = ultimos_4_valores_pib)

# Revertir la transformación Box-Cox
pred_PIB_sarima <- InvBoxCox(pred_PIB_boxcox_sarima, lamda)

# ------ 4. JUNTAMOS TRAIN/TEST Y GRAFICAMOS ----- #
ts_final_PIB_sarima <- ts(c(PIB_test_unidades_ori, pred_PIB_sarima), frequency = 4, start = start(PIB_train))
autoplot(ts_final_PIB_sarima) 


# ------- 5. ACCURACY CON LAS UNIDADES ORIGINALES ----- #
accuracy(PIB_test_unidades_ori,pred_PIB_sarima [6:9])
accuracy(PIB_test, prediccion_PIB_sarima$mean)



################################ ARIMAX CON VARIABLES EXOGENAS #################
# | Modelo           | Serie dependiente                             | Variables externas                                                                  |
#   | ---------------- | --------------------------------------------- | ----------------------------------------------------------------------------------- |
#   | ARIMAX / SARIMAX | Estacionaria (diferenciada)                   | Puede estar original, pero diferenciar si hay fuerte tendencia o varianza creciente |
#   | VAR              | Estacionaria (misma integración que exógenas) | Deben ser estacionarias (o usar VECM si hay cointegración)                          |
#   

# 1. -------------------- Juntamos las series en un mismo df -------------------
# cogemos solo desde el año 2000 como los anteriores modelos porque además no tenemos
# el mismo comienzo en las series temporales por las diferenciaciones --> linea 13
variables_exogenas_st <- cbind(
  window(stock_market_estacionaria, start=c(2000,1)),
  window(unemployment_ts_estacional, start=c(2000,1)),
  window(ms_ts_est_1, start=c(2000,1))
)

# 2. --------------------------- TRAIN/TEST ---------------------------------- #
variables_exo_train <- window(variables_exogenas_st, start = c(2000,1), end = c(2021,2))
variables_exo_test <- window(variables_exogenas_st, start = c(2021,3), end = c(2022,2))


# 3. --------------------------------- MODELO -------------------------------- #
arimax_PIB <- auto.arima(PIB_train, xreg = variables_exo_train)
pred_PIB_arimax<- forecast(arimax_PIB, xreg= variables_exo_test, h = length(PIB_test) + 2, level = 90)

summary(variables_exo_test)
any(is.na(variables_exo_test))
coef(arimax_PIB)

autoplot(pred_PIB_arimax)
checkresiduals(pred_PIB_arimax)

# 3. --------------------------------- PREDICCIONES -------------------------- #
predicciones_PIB_arimax <- window(pred_PIB_arimax$mean, start = c(2022,2))
# convertimos a serie temporal
predicciones_PIB_ts_arimax<- ts(predicciones_PIB_arimax, frequency = 4, start = c(2022,2))

# juntamos con la serie original
ts_final_PIB_arimax<- ts(c(PIB_ts_est_2, predicciones_PIB_ts_arimax), frequency = 4, start = start(PIB_ts_est_2))
autoplot(ts_final_PIB_arimax)
accuracy_PIB_arimax<- accuracy(pred_PIB_arimax, PIB_test)


# 4. --------------------------------- REVERTIMOS ---------------------------- #
# Revertir la diferencia regular
pred_PIB_diff4_arimaX <- diffinv(pred_PIB_arimax$mean,
                                 lag = 1,
                                 xi = ultimo_valor_dif_pib)

# Revertir la diferencia estacional
pred_PIB_boxcox_arimaX <- diffinv(pred_PIB_diff4_arimaX,
                                  lag = 4,
                                  xi = ultimos_4_valores_pib)

# Revertir la transformación Box-Cox
pred_PIB_arimax <- InvBoxCox(pred_PIB_boxcox_arimaX, lamda)

# ------ 4. JUNTAMOS TRAIN/TEST Y GRAFICAMOS ----- #
ts_final_PIB_arimax <- ts(c(PIB_train, pred_PIB_arimax), frequency = 4, start = start(PIB_train))
autoplot(ts_final_PIB_sarima)

############################# MODELOS ##########################################
# Parte no estacional:
#   AR (autoregresivo) = 0 → no usa rezagos autoregresivos. --> no depende de rezagos anteriores para explicar la serie en si misma
# pero por el MA si depende de errores pasados
# d (diferenciación) = 0 → no diferencia adicional (porque ya quitaste tendencia y estacionalidad).
# MA (media móvil) = 2 → los errores de los últimos 2 periodos son útiles para explicar la dinámica actual.

# Parte estacional (con periodo [4]):
#     AR estacional = 0
# Diferenciación estacional = 1 → diferencia estacional con periodo 4.
# MA estacional = 1 → un término de media móvil estacional.

# En resumen: el modelo combina un MA(2) con un SMA(1) estacional, con una diferencia estacional de orden 1.

# ----------- INTERPRETACIÓN PRACTICA: 

# El proceso del IPC, una vez quitada la tendencia y la estacionalidad "explícita", todavía tiene dependencia de tipo media móvil (choques pasados siguen afectando).
# Hay un patrón estacional con periodo 4 que se refleja en la necesidad de un término MA estacional (rezagos de 4 períodos).
# Esto tiene sentido si tus datos son trimestrales, porque [4] implicaría un ciclo de 4 trimestres = un año.

# ---------- POR ESO HAY QUE: 
# Revisar los residuos del modelo con checkresiduals() para ver si parecen ruido blanco.
# Si los residuos se ven bien (sin autocorrelación ni estacionalidad sobrante), entonces tu modelo es válido.
# Con eso, ya puedes hacer predicciones con forecast().

