library(vars)
library(lubridate)
library(dplyr)
library(ggplot2)
library(zoo)
library(stringr)
library(fpp2)
library(readxl)     
library(gridExtra) 
library(plotly)
library(tseries)
library(gt)
library(cowplot)

# ------------------------------------------------------------------------------
#                    CARGAMOS LAS SERIES TEMPORALES LIMPIAS
# ------------------------------------------------------------------------------
setwd(".\\Datos")

PIB_ts_trimestral_limpia <- readRDS("DatosTransformados\\PIB_ts_trimestral_limpia.rds")
IPC_ts_trimestral_limpia <- readRDS("DatosTransformados\\IPC_ts_trimestral_limpia.rds")
money_supply_ts_trimestral_limpia <- readRDS("DatosTransformados\\money_supply_ts_trimestral_limpia.rds")
stock_market_ts_trimestral_limpia <- readRDS("DatosTransformados\\stock_market_ts_trimestral_limpia.rds")
unempoloyment_ts_trimestral_limpia <- readRDS("DatosTransformados\\unempoloyment_ts_trimestral_limpia.rds")

# Paleta de colores para los graficos
colores_laboral_kutxa <- c("Verde" = "#84BD00", "Magenta" = "#9B2D20", "Morado" = "#5F1F5E")


############################ TRANSFORMACIONES PIB ##############################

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

# ------------------------------------------------------------------------------
#                            DIVIDIMOS TRAIN Y TEST
# ------------------------------------------------------------------------------
PIB_train <- window(PIB_ts_trimestral_limpia, start = c(2014,1), end = c(2021,4))
PIB_test  <- window(PIB_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))

# ------------------------------------------------------------------------------
#                TRANSFORMACIONES PIB PARA VOLVERLO ESTACIONARIA
# ------------------------------------------------------------------------------
# TRANSFORMACIONES
tsdisplay(PIB_train) # varianza, estacionalidad y tendencia

#-------------------------- 1. varianza
log_pib <- log(PIB_train)
tsdisplay(log_pib)

#-------------------------- 2. tendencia 
tsdisplay(diff(log_pib))# todavia tiene tendencia
tsdisplay(diff(diff(log_pib))) #mejor

#--------------------------  3. estacionalidad
gglagplot(log_pib)
gglagplot(diff(log_pib))
autoplot(decompose(log_pib))
tsdisplay(diff(diff(diff(log_pib,lag=4))))# le hemos quitado la estacionalidad

# ---------------------- pasamos el test y guardamos
log_pib <- log(PIB_train)
pib_ts_estacionaria <- diff(diff(log(PIB_train),lag=4))
test_estacionaria(pib_ts_estacionaria)

# ------------------------------------------------------------------------------
#                GUARDAMOS VALORES PARA LAS REVERSIONES DE DESPUÉS
# ------------------------------------------------------------------------------

# VALORES QUE TENEMOS QUE GUARDAR
# hemos aplicado : diff(diff(pib_boxcox_train,lag=4))
log_pib # de este guardamos 
pib_diff4_train <- diff(log_pib,lag=4) 
ultimo_valor_diff <- tail(pib_diff4_train,1)   # para revertir diff no estacional
ultimos_4_valores <- tail(log_pib,4)  # para revertir diff estacional


############################### MODELO AUTO ARIMA ##############################
modelo_auto_PIB <- auto.arima(
  pib_ts_estacionaria,
 seasonal = FALSE, d=0, D=0)
summary(modelo_auto_PIB)
n <- checkresiduals(modelo_auto_PIB) 
if (n$p.value>0.05){
  print("No se rechaza la hipotesis nula (los residuos son ruido blanco)")
} else{
  print("Se rechaza la hipotesis nula")
}

# ------------------------------------------------------------------------------
#                               PREDICCIONES
# ------------------------------------------------------------------------------
pred_PIB_auto <- forecast(modelo_auto_PIB, 
                          h = length(PIB_test),
                          level = 90)
autoplot(pred_PIB_auto)
# ExtraeMOS las predicciones del modelo
pred_trans_mean <- pred_PIB_auto$mean


# ------------------------------------------------------------------------------
#                               REVERTIR PREDICCIONES
# ------------------------------------------------------------------------------
# revertimos la diferencia no estacional 
pred_rev1 <- diffinv(pred_trans_mean,
                     differences = 1, 
                     xi = ultimo_valor_diff)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
pred_PIB_original <- exp(pred_rev2)

# ------------------------------------------------------------------------------
#                               ACCURACY Y GRAFICO
# ------------------------------------------------------------------------------
accuracy(pred_PIB_original , PIB_test)
checkresiduals(modelo_auto_PIB)
autoplot(PIB_ts_trimestral_limpia, size = 0.6)+ 
  autolayer(ts(pred_PIB_original, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),size=0.6)+
   theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo auto arima (0,0,0)",
    y = "PIB")  +
  theme(legend.position = "none")



############################## MODELO ARIMA ####################################
# ------------------------------------------------------------------------------
#                      ELECCION DE PARAMETROS + MODELO
# ------------------------------------------------------------------------------
tsdisplay(pib_ts_estacionaria) 

modelo_PIB_manual <- Arima(pib_ts_estacionaria,
                           order = c(1,0,0),
                           seasonal = list(order = c(0,0,0),
                           period = 4))
summary(modelo_PIB_manual)
checkresiduals(modelo_PIB_manual)
# miramos si son ruido blanco
n <- checkresiduals(modelo_PIB_manual)
if (n$p.value>0.05){
  print("No se rechaza la hipotesis nula (los residuos son ruido blanco)")
} else{
  print("Se rechaza la hipotesis nula")
}

# ------------------------------------------------------------------------------
#                               PREDICCIONES
# ------------------------------------------------------------------------------
prediccion_PIB_manual <- forecast(modelo_PIB_manual,
                                  h = length(PIB_test), 
                                  level = 90)


# ------------------------------------------------------------------------------
#                               REVERSION DE PREDICCIONES
# ------------------------------------------------------------------------------
# Revertir la diferencia regular
# revertimos la diferencia no estacional 
pred_rev1 <- diffinv(prediccion_PIB_manual$mean,
                     differences = 1, 
                     xi = ultimo_valor_diff)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
pred_PIB_manual_revertido <- exp(pred_rev2)


# ------------------------------------------------------------------------------
#                               ACCURACY + GRAFICO
# ------------------------------------------------------------------------------
accuracy(pred_PIB_manual_revertido, PIB_test) #mejores resultados que auto arima
checkresiduals(modelo_auto_PIB)

grafico_arima_pib <- autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_PIB_manual_revertido, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
               size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMA (1,0,0)",
    y = "PIB")  +
   theme(legend.position = "none")


############################### MODELO SARIMA ##################################
# ------------------------------------------------------------------------------
#                        SARIMA (AUTO CON ESTACIONALIDAD)
# ------------------------------------------------------------------------------
modelo_PIB_sarima <- auto.arima(pib_ts_estacionaria, seasonal = T)
summary(modelo_PIB_sarima)
checkresiduals(modelo_PIB_sarima)

n <- checkresiduals(modelo_PIB_sarima)
if (n$p.value>0.05){
  print("No se rechaza la hipotesis nula (los residuos son ruido blanco)")
} else{
  print("Se rechaza la hipotesis nula")
}

# ------------------------------------------------------------------------------
#                               PREDICCIONES
# ------------------------------------------------------------------------------
prediccion_PIB_sarima <- forecast(modelo_PIB_sarima,
                                  h = length(PIB_test), 
                                  level = 90)

# ------------------------------------------------------------------------------
#                       REVERSION DE PREDICCIONES
# ------------------------------------------------------------------------------
# Revertir la diferencia regular
# Revertir la diferencia regular
# revertimos la diferencia no estacional 
pred_rev1 <- diffinv(prediccion_PIB_sarima$mean,
                     differences = 1, 
                     xi = ultimo_valor_diff)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
pred_PIB_sarima_revertido <- exp(pred_rev2)


# ------------------------------------------------------------------------------
#                               ACCURACY + GRAFICO
# ------------------------------------------------------------------------------
accuracy(pred_PIB_sarima_revertido, PIB_test) #mejores resultados que auto arima

grafico_sarima_pib <- autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_PIB_sarima_revertido, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo SARIMA",
    y = "PIB")  +
  theme(legend.position = "none")



############################### MODELO ARIMAX ##################################
# ------------------------------------------------------------------------------
#                       cargamos variables exogenas:
# ------------------------------------------------------------------------------
money_supply_ts_trimestral_limpia <- readRDS("DatosTransformados\\money_supply_ts_trimestral_limpia.rds")
stock_market_ts_trimestral_limpia <- readRDS("DatosTransformados\\stock_market_ts_trimestral_limpia.rds")
unempoloyment_ts_trimestral_limpia <- readRDS("DatosTransformados\\unempoloyment_ts_trimestral_limpia.rds")

# ------------------------------------------------------------------------------
#                         train/test igual que pib
# ------------------------------------------------------------------------------

st_m_train <- window(stock_market_ts_trimestral_limpia, start = c(2014,1), end = c(2021,4))
st_m_test  <- window(stock_market_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))

ms_train <- window(money_supply_ts_trimestral_limpia, start = c(2014,1), end = c(2021,4))
ms_test  <- window(money_supply_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))

un_train <- window(unempoloyment_ts_trimestral_limpia, start = c(2014,1), end = c(2021,4))
un_test  <- window(unempoloyment_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))


# ------------------------------------------------------------------------------
#                         convertimos estacionaria
# ------------------------------------------------------------------------------
#  ----------- stock market
tsdisplay(st_m_train) # sobre todo tiene tendencia

# 1. varianza
tsdisplay(log(st_m_train)) # no hay diferencia, no tiene varianza

# 2. tendencia
tsdisplay(diff(st_m_train)) # aun tiene tendencia
tsdisplay(diff(diff(st_m_train))) # observamos que apenas tiene tendencia
autoplot(decompose(diff(diff(st_m_train))))

# 3. estacionalidad
autoplot(decompose(st_m_train)) # no tiene estacionalidad fuerte
var(decompose(st_m_train)$seasonal) / var(decompose(st_m_train)$x)
# 0.007422063 valor muy bajo --> indica que no tiene apenas estacionalidad

# pasamos el test
test_estacionaria(diff(diff(st_m_train))) #pasa dos tests
# guardamos
st_train_estacionaria <- diff(diff(st_m_train))

# ---------------- 2. MONEY SUPPLY
tsdisplay(ms_train) # alta tendencia, no parece tener ni estacionalidad ni varianza

# 1. varianza
tsdisplay(log(ms_train)) # conseguimos quitarle varianza


# 2. quitamos tendencia --> diferenciamos 
tsdisplay(diff(ms_train)) # aun tiene tendencia, volvemos a diferenciar
tsdisplay(diff(ms_train,2)) # quitamos tendencia 

# 3. estacionalidad
autoplot(decompose(ms_train)) 
var(decompose(ms_train)$seasonal) / var(decompose(ms_train)$x)
#   0.0001093999 valor muy bajo --> indica que no tiene apenas estacionalidad

# 4. pasamos el test --> pasa dos tests
test_estacionaria(diff(diff(log(ms_train)))) # pasa dos test

# guardamos
ms_train_estacionaria <- diff(diff(log(ms_train)))

# --------------------- UNEMPLOYMENT RATE
tsdisplay(un_train)

# 1. varianza 
tsdisplay(log(un_train)) # no hay diferencia, no tiene varianza

# 2. tendencia
tsdisplay(diff(un_train)) # le hemos quitado tendencia

# 3. estacionalidad
gglagplot(un_train)
gglagplot(diff(un_train)) #entre lag = 2 y lag=4
tsdisplay(diff(un_train))
tsdisplay(diff(un_train,lag=4)) # mejor
tsdisplay(diff(un_train,lag=2)) 

# probamos diferenciando
tsdisplay(diff(diff(un_train,lag=4))) # no hay mejora y no pasa el test estacionario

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
start(pib_ts_estacionaria)

# quitamos valores que no hay en PIB en las variables exogenas 
variables_exo_train <- window(variables_exo_train, start = c(2015,2))


# test
variables_exo_test <- cbind(st_m_test,
                            ms_test,
                            un_test)
# Reordenar y asegurar nombres
colnames(variables_exo_test) <- colnames(variables_exo_train)


# ------------------------------------------------------------------------------
#                      creamos modelo arimax con auto arima
# ------------------------------------------------------------------------------
arimax_pib <- auto.arima(pib_ts_estacionaria, xreg = variables_exo_train)


# HAY QUE REVERTIR LOS DE TEST PERO COMO AL DIFERNCIARLO PERDEMOS VALORES,
# JUNTAMOS CON LOS VALORES FALTANTES DEL TRAIN
# 1. stock market: se le ha aplicado doble diferencia, juntamos con los ultimos dos valores de train

st_m_full <- ts(c(tail(st_m_train, 2), st_m_test),
                start = start(tail(st_m_train, 2)),
                frequency = 4)
st_m_test_est <- diff(diff(st_m_full))
st_m_test_est <- window(st_m_test_est, start = c(2022,1), end = c(2022,3))


# 2. money supply : diff(diff(log(ms_train))) --> juntamos con ultimos dos valores también 
ms_full <- ts(c(tail(ms_train,2), ms_test),
              start = start(tail(ms_train, 2)),
              frequency = 4)
ms_test_est <- diff(diff(log(ms_full)))
ms_test_est <- window(ms_test_est, start = c(2022,1), end = c(2022,3))

# 3. unemployment : diff(un_train,lag=4) --> ultimos cuatro valores
un_full <- ts(c(tail(un_train,4), un_test),
              start = start(tail(un_train, 4)),
              frequency = 4)
un_test_est <- diff(un_full, lag = 4)
un_test_est <- window(un_test_est, start = c(2022,1), end = c(2022,3))


# combinarlas
variables_exo_test_est <- cbind(st_m_test_est, ms_test_est, un_test_est)
colnames(variables_exo_test_est) <- colnames(variables_exo_train)


# ----------- PREDICCIONES
forecast_pib_arimax<- forecast(arimax_pib, 
                               xreg= variables_exo_test_est,
                               h = length(PIB_test), 
                               level = 90)

predicciones_arimax <- forecast_pib_arimax$mean
checkresiduals(arimax_pib)


# ------------------------------------------------------------------------------
#                         revertimos los valores
# ------------------------------------------------------------------------------
# no hace falta revertir con las transformaciones realizadas a las variables exogenas
# porque eso solo afecta al modelo. Las predicciones de forecast tienen las unidades
# de las transformaciones realizadas al Pib train. 
# Revertir la diferencia regular
pred_rev1 <- diffinv(predicciones_arimax,
                     differences = 1, 
                     xi = ultimo_valor_diff)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el logaritmo
predicciones_arimax_revertido <- exp(pred_rev2)


# ------------------------------------------------------------------------------
#                         accuracy y graficamos
# ------------------------------------------------------------------------------
accuracy(PIB_test,predicciones_arimax_revertido)
grafico_arimax_auto_pib <- autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(predicciones_arimax_revertido, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMAX (AUTO.ARIMA)",
    y = "PIB")  +
  theme(legend.position = "none")


############################### ARIMAX CON ARIMA ###############################

# ------------------------------------------------------------------------------
#                creamos modelo arimax con arima (mismos parametros)
# ------------------------------------------------------------------------------
arimax_pib_arima <- Arima(pib_ts_estacionaria, order = c(1,0,0),
                          seasonal = list(order = c(0,0,0),
                                          period = 4),
                          xreg = variables_exo_train)


forecast_pib_arimax_arima <- forecast(arimax_pib_arima, 
                                      xreg= variables_exo_test_est,
                                      h = length(PIB_test), 
                                      level = 90)

predicciones_arimax_arima <- forecast_pib_arimax_arima$mean
checkresiduals(arimax_pib_arima)


# ------------------------------------------------------------------------------
#                         revertimos los valores
# ------------------------------------------------------------------------------
# no hace falta revertir con las transformaciones realizadas a las variables exogenas
# porque eso solo afecta al modelo. Las predicciones de forecast tienen las unidades
# de las transformaciones realizadas al Pib train. 
# Revertir la diferencia regular
pred_rev1 <- diffinv(predicciones_arimax,
                     differences = 1, 
                     xi = ultimo_valor_diff)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
predicciones_arimax_revertido_arima <- exp(pred_rev2)



# ------------------------------------------------------------------------------
#                         accuracy y graficamos
# ------------------------------------------------------------------------------
accuracy(PIB_test,predicciones_arimax_revertido_arima)
grafico_arimax_arima_pib <- autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(predicciones_arimax_revertido_arima, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMAX (ARIMA)",
    y = "PIB")  +
  theme(legend.position = "none")




################################ MODELOS VAR ###################################
# PARA VARS JUNTAMOS TODOS LOS DATOS EN UN MISMO DF

df_vars <- cbind(pib_ts_estacionaria,variables_exo_train)
df_vars <- data.frame(lapply(df_vars, as.numeric))
df_vars <- as.matrix(df_vars)

# seleccionamos p optimo
VARselect(df_vars, lag.max = 3, type = "none") # no funcion

# ------------------------------------------------------------------------------
#                                modelo
# ------------------------------------------------------------------------------
modelo_var_pib <- VAR(df_vars, p = 2, type = "none")
summary(modelo_var_pib)


# verificamos autocorrelacion y estabilidad
serial.test(modelo_var_pib, lags.pt = 10, type = "PT.asymptotic")
stability(modelo_var_pib)

# ------------------------------------------------------------------------------
#                               predicciones
# ------------------------------------------------------------------------------

# predicción VAR con horizonte igual al tamaño del test
pred_var <- predict(modelo_var_pib, n.ahead = length(PIB_test), ci = 0.90)

# ver resultados
pred_var
predicciones_vars_pib <- pred_var$fcst$pib_ts_estacionaria
predicciones_vars_pib <- predicciones_vars_pib[, "fcst"]

# ------------------------------------------------------------------------------
#                                 revertimos
# ------------------------------------------------------------------------------
pred_rev1 <- diffinv(predicciones_vars_pib,
                     differences = 1, 
                     xi = ultimo_valor_diff)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
predicciones_vars_revertido_pib <- exp(pred_rev2)


# ------------------------------------------------------------------------------
#                         accuracy y graficamos
# ------------------------------------------------------------------------------
accuracy(predicciones_vars_revertido_pib,PIB_test)
autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(predicciones_vars_revertido_pib, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo VARS",
    y = "PIB")  +
  theme(legend.position = "none")

################################ MODELOS VAR ###################################
# PARA VARS JUNTAMOS TODOS LOS DATOS EN UN MISMO DF

df_vars <- cbind(pib_ts_estacionaria,variables_exo_train)
df_vars <- data.frame(lapply(df_vars, as.numeric))
df_vars <- as.matrix(df_vars)

# seleccionamos p optimo
VARselect(df_vars, lag.max = 3, type = "none") # no funcion

# ------------------------------------------------------------------------------
#                                modelo
# ------------------------------------------------------------------------------
modelo_var_pib <- VAR(df_vars, p = 2, type = "none")
summary(modelo_var_pib)


# verificamos autocorrelacion y estabilidad
serial.test(modelo_var_pib, lags.pt = 10, type = "PT.asymptotic")
stability(modelo_var_pib)

# ------------------------------------------------------------------------------
#                               predicciones
# ------------------------------------------------------------------------------

# predicción VAR con horizonte igual al tamaño del test
pred_var <- predict(modelo_var_pib, n.ahead = length(PIB_test), ci = 0.90)

# ver resultados
pred_var
predicciones_vars_pib <- pred_var$fcst$pib_ts_estacionaria
predicciones_vars_pib <- predicciones_vars_pib[, "fcst"]

# ------------------------------------------------------------------------------
#                                 revertimos
# ------------------------------------------------------------------------------
pred_rev1 <- diffinv(predicciones_vars_pib,
                     differences = 1, 
                     xi = ultimo_valor_diff)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
predicciones_vars_revertido_pib <- exp(pred_rev2)


# ------------------------------------------------------------------------------
#                         accuracy y graficamos
# ------------------------------------------------------------------------------
accuracy(predicciones_vars_revertido_pib,PIB_test)
autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(predicciones_vars_revertido_pib, 
               start=c(2021,3),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo VARS",
    y = "PIB")  +
  theme(legend.position = "none")


############################# ELEGIMOS MEJOR MODELO ############################

# ------------------------------------------------------------------------------
#                               TABLA COMPARATIVA
# ------------------------------------------------------------------------------
accuracy_auto_arima <- accuracy(PIB_test, pred_PIB_original)
accuracy_arima <- accuracy(PIB_test,pred_PIB_manual_revertido)
accuracy_sarima <- accuracy(PIB_test,pred_PIB_sarima_revertido)
accuracy_arimax_auto <- accuracy(predicciones_arimax_revertido, PIB_test) [,-c(6,7)]
accuracy_arimax_arima <- accuracy(predicciones_arimax_revertido_arima, PIB_test)[,-c(6,7)]
accuracy_vars <- accuracy(predicciones_vars_revertido_pib,PIB_test) [,-c(6,7)]

tabla_comparativa_pib <- rbind(accuracy_auto_arima,
                               accuracy_arima,
                               accuracy_sarima,
                               accuracy_arimax_auto,
                               accuracy_arimax_arima,
                               accuracy_vars)

rownames(tabla_comparativa_pib) <- c("Modelo auto arima (0,1,0)",
                                     "Modelo Arima (1,0,0)(0,0,0)[4]",
                                     "Modelo Sarima(0,1,0)",
                                     "Modelo arimax auto",
                                     "Modelo Arimax(1,0,0)(0,0,0)[4]",
                                     "Modelo Vars")

# vamos a añadir también los coeficientes AIC cada modelo

AIC(modelo_auto_PIB)
AIC(modelo_PIB_manual)
AIC(modelo_PIB_sarima)
AIC(arimax_pib)
AIC(arimax_pib_arima)

AIC <- c(-142.3805,-142.1518, -144.395,-137.0821,-137.2325,0)
tabla_comparativa_pib <- cbind(tabla_comparativa_pib,AIC) # ELEGIMOS MODELO ARIMA


# ------------------------------------------------------------------------------
#                  TABLA VISUAL DE MAPE, AIC, RMSE, MAE, ME 
# ------------------------------------------------------------------------------

# Convertir a data.frame y agregar columna Modelo
tabla <- as.data.frame(tabla_comparativa_pib)
tabla$Modelo <- rownames(tabla)

# Reordenar columnas: Modelo primero, AIC al final
tabla <- tabla[, c("Modelo", "MAPE", "ME", "MAE", "RMSE", "AIC")]

# Crear la tabla con gt
gt_tabla <- tabla %>%
  gt() %>%
  tab_header(
    title = md("**Comparativa de Modelos ARIMA / ARIMAX / VARS**"),
    subtitle = "Indicadores: MAPE, ME, MAE, RMSE, AIC"
  ) %>%
  fmt_number(
    columns = c(MAPE, ME, MAE, RMSE, AIC),
    decimals = 3
  ) %>%
  data_color(
    columns = c(MAPE, ME, MAE, RMSE, AIC),
    colors = scales::col_numeric(
      palette = c("#00BFC4", "#F8766D", "#7CAE00"),
      domain = NULL
    )
  ) %>%
  tab_style(
    style = list(
      cell_text(weight = "bold", color = "white"),
      cell_fill(color = "#2b2d42")
    ),
    locations = cells_column_labels(everything())
  ) %>%
  tab_options(
    table.font.size = px(14),
    table.border.top.width = px(2),
    table.border.top.color = "#2b2d42",
    table.border.bottom.color = "#2b2d42",
    column_labels.border.bottom.color = "#2b2d42",
    heading.align = "center",
    data_row.padding = px(6)
  )

# Mostrar la tabla
gt_tabla

############################## CROSS VALIDATION ################################
# al ver que las variables exogenas no tienen correlacion y los indicadores son bastante
# peores, se va a realizar el cross validation para los modelos, autoarima, arima y sarima
# pero sobre las unidades estacionarias porque solo nos interesa comparar estos modelos


# ------------------------------------------------------------------------------
#                                CREAMOS FUNCIONES
# ------------------------------------------------------------------------------

f_auto_arima <- function(x,h){ 
  prediccion <- forecast(auto.arima(x, seasonal=F),h) 
  return(prediccion)
}

f_arima <- function(x,h){
  prediccion <- forecast(Arima(x,order=c(1,0,0)),h)
  return(prediccion)
}

f_sarima <- function(x,h){ 
  prediccion <- forecast(auto.arima(x, seasonal=T),h) 
  return(prediccion)
}


# ------------------------------------------------------------------------------
#                  TSCV Y METRICAS: RMSE, MAE, ME 
# ------------------------------------------------------------------------------

# auto arima:
tscv_pib_AUTO <- tsCV(pib_ts_estacionaria,f_auto_arima,h=3)
tscv_pib_AUTO
# MAE
mae_pib_auto <- colMeans(abs(tscv_pib_AUTO), na.rm = TRUE)

# RMSE
rmse_pib_auto <- sqrt(colMeans(tscv_pib_AUTO^2, na.rm = TRUE))

# ME
me_pib_auto <-colMeans(tscv_pib_AUTO, na.rm = TRUE)


# arima manual
tscv_pib_manual <- tsCV(pib_ts_estacionaria,f_arima,h=3)
tscv_pib_manual

# MAE
mae_pib_manual <- colMeans(abs(tscv_pib_manual), na.rm = TRUE)

# RMSE
rmse_pib_manual <- sqrt(colMeans(tscv_pib_manual^2, na.rm = TRUE))

# ME
me_pib_manual <-colMeans(tscv_pib_manual, na.rm = TRUE)

#  sarima
tscv_pib_sarima <- tsCV(pib_ts_estacionaria,f_sarima,h=3)
tscv_pib_sarima

# MAE
mae_pib_sarima <- colMeans(abs(tscv_pib_sarima), na.rm = TRUE)

# RMSE
rmse_pib_sarima <- sqrt(colMeans(tscv_pib_sarima^2, na.rm = TRUE))

# ME
me_pib_sarima <-colMeans(tscv_pib_sarima, na.rm = TRUE)

# ------------------------------------------------------------------------------
#                   JUNTAMOS EN UNA TABLA Y ELEGIMOS MODELO
# ------------------------------------------------------------------------------
# Definir horizontes
horizontes <- 1:3

# Crear data.frame combinando todos los modelos y métricas
tabla_comparativa_cross_validation <- data.frame(
  Modelo    = rep(c("Auto ARIMA", "ARIMA manual", "SARIMA"), each = length(horizontes)),
  Horizonte = rep(horizontes, times = 3),
  RMSE      = c(rmse_pib_auto, rmse_pib_manual, rmse_pib_sarima),
  MAE       = c(mae_pib_auto, mae_pib_manual, mae_pib_sarima),
  ME        = c(me_pib_auto, me_pib_manual, me_pib_sarima)
)

# Mostrar tabla
tabla_comparativa_cross_validation

# Crear tabla comparativa consolidada
tabla_comparativa <- data.frame(
  Horizonte = 1:3,
  
  # RMSE
  RMSE_AutoARIMA = rmse_pib_auto,
  RMSE_ARIMA     = rmse_pib_manual,
  RMSE_SARIMA    = rmse_pib_sarima,
  
  # MAE
  MAE_AutoARIMA = mae_pib_auto,
  MAE_ARIMA     = mae_pib_manual,
  MAE_SARIMA    = mae_pib_sarima,
  
  # ME
  ME_AutoARIMA = me_pib_auto,
  ME_ARIMA     = me_pib_manual,
  ME_SARIMA    = me_pib_sarima
)

# Mostrar tabla
tabla_comparativa


############################ PREDICCIONES REALES ###############################
# elegimos el modelo arima con estacionalidad ya que tiene los mejores parametros
# el mismo proceso que para la validacion

# 1. CONVERTIMOS A ESTACIONARIA --> diff(diff(log(pib_train),lag=4))
PIB_ts_entero_estacionario <- diff(diff(log(PIB_ts_trimestral_limpia),lag=4))

# 2. CREAMOS MODELO 
modelo_PIB <- Arima(PIB_ts_entero_estacionario, order = c(1,0,0),
                    seasonal= list(order = c(0,0,0),period=4))

summary(modelo_PIB)
checkresiduals(modelo_PIB)

# 3. PREDICCIONES 
forecast_PIB <- forecast(modelo_PIB,
                         h = 1, 
                         level = 90)


# 4. REVERTIMOS --> guardamos valores
pib_entero_log <- log(PIB_ts_trimestral_limpia) # de este guardamos 
pib_diff <- diff(pib_entero_log,lag=4) 
ultimo_valor_pib <- tail(pib_diff,1)   # para revertir diff no estacional
ultimos_4_valores_pib <- tail(pib_entero_log,4)  # para revertir diff estacional


pred_rev1 <- diffinv(forecast_PIB$mean,
                     differences = 1, 
                     xi = ultimo_valor_pib)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = ultimos_4_valores_pib)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el logaritmo
prediccion_pib_2022_4 <- exp(pred_rev2) ; prediccion_pib_2022_4


######################### GRAFICAMOS #######################

# limite inferior
limite_inferior_pib <- diffinv(forecast_PIB$lower[1], 
                               differences = 1, 
                               lag=1,
                               xi = ultimo_valor_pib)
limite_inferior_pib <- limite_inferior_pib[-1]

limite_inferior_pib <- diffinv(limite_inferior_pib, 
                               lag = 4, 
                               differences = 1, 
                               xi = ultimos_4_valores_pib)
limite_inferior_pib <- limite_inferior_pib[-(1:4)]  # eliminar los valores iniciales (4)

limite_inferior_pib <- exp(limite_inferior_pib); limite_inferior_pib

#limite superior
limite_superior_pib <- diffinv(forecast_PIB$upper[1], 
                               differences = 1, 
                               lag=1,
                               xi = ultimo_valor_pib)
limite_superior_pib <- limite_superior_pib[-1]

limite_superior_pib <- diffinv(limite_superior_pib, 
                               lag = 4, 
                               differences = 1, 
                               xi = ultimos_4_valores_pib)
limite_superior_pib <- limite_superior_pib[-(1:4)]  # eliminar los valores iniciales (4)

limite_superior_pib <- exp(limite_superior_pib); limite_superior_pib

################################## GRAFICAMOS ##################################
# --- DataFrames de PIB ---
df_pib_total <- data.frame(
  Trimestre = as.numeric(time(PIB_ts_trimestral_limpia)),
  PIB = as.numeric(PIB_ts_trimestral_limpia)
)

df_pib_forecast <- data.frame(
  Trimestre = seq(max(time(PIB_ts_trimestral_limpia)) + 0.25,
                  by = 0.25, length.out = 1),
  Prediccion = prediccion_pib_2022_4,
  Lower = limite_inferior_pib,
  Upper = limite_superior_pib
)

# Banda de predicción
df_pib_band <- data.frame(
  Trimestre = c(df_pib_forecast$Trimestre - 0.1, df_pib_forecast$Trimestre + 0.1),
  ymin = rep(df_pib_forecast$Lower, 2),
  ymax = rep(df_pib_forecast$Upper, 2)
)

# Colores Laboral Kutxa
colores_laboral_kutxa <- c(
  "Verde" = "#76B82A",
  "Magenta" = "#C10E5C"
)

# --- Gráfico principal ---
p_pib_main <- ggplot() +
  geom_line(data = df_pib_total, aes(x = Trimestre, y = PIB),
            color = colores_laboral_kutxa["Verde"], linewidth = 1) +
  geom_ribbon(data = df_pib_band,
              aes(x = Trimestre, ymin = ymin, ymax = ymax),
              fill = colores_laboral_kutxa["Magenta"], alpha = 0.2) +
  geom_errorbar(data = df_pib_forecast,
                aes(x = Trimestre, ymin = Lower, ymax = Upper),
                color = colores_laboral_kutxa["Magenta"], width = 0.05, linewidth = 1) +
  geom_point(data = df_pib_forecast,
             aes(x = Trimestre, y = Prediccion),
             color = colores_laboral_kutxa["Magenta"], size = 3) +
  geom_text(
    data = df_pib_forecast,
    aes(x = Trimestre, y = Prediccion,
        label = round(Prediccion, 2)),
    vjust = -1,
    color = colores_laboral_kutxa["Magenta"],
    size = 3.5,
    fontface = "bold"
  ) +
  labs(
    title = "Predicción del PIB para el año 2022 Q4",
    x = "Trimestre",
    y = "PIB (en miles de millones)"
  ) +
  theme_minimal()

# --- Zoom (últimos 4 años + predicción) ---
x_min <- tail(df_pib_total$Trimestre, 16)[1]   # ~4 años
x_max <- max(df_pib_forecast$Trimestre) + 0.25
y_min <- min(df_pib_total$PIB, df_pib_forecast$Lower) * 0.98
y_max <- max(df_pib_total$PIB, df_pib_forecast$Upper) * 1.02

# Etiquetas: solo Q4 de cada año
años_zoom <- floor(x_min):ceiling(x_max)
breaks_all <- años_zoom + 0.75  # Q4 = año + 0.75
labels_all <- paste0(años_zoom, " Q4")

# --- Gráfico zoom ---
p_pib_zoom <- ggplot() +
  geom_line(data = df_pib_total, aes(x = Trimestre, y = PIB),
            color = colores_laboral_kutxa["Verde"], linewidth = 1) +
  geom_ribbon(data = df_pib_band,
              aes(x = Trimestre, ymin = ymin, ymax = ymax),
              fill = colores_laboral_kutxa["Magenta"], alpha = 0.2) +
  geom_errorbar(data = df_pib_forecast,
                aes(x = Trimestre, ymin = Lower, ymax = Upper),
                color = colores_laboral_kutxa["Magenta"], width = 0.05, linewidth = 1) +
  geom_point(data = df_pib_forecast,
             aes(x = Trimestre, y = Prediccion),
             color = colores_laboral_kutxa["Magenta"], size = 3) +
  geom_text(
    data = df_pib_forecast,
    aes(x = Trimestre, y = Prediccion,
        label = round(Prediccion, 2)),
    vjust = -1,
    color = colores_laboral_kutxa["Magenta"],
    size = 3,
    fontface = "bold"
  ) +
  coord_cartesian(xlim = c(x_min, x_max), ylim = c(y_min, y_max), expand = FALSE) +
  scale_x_continuous(breaks = breaks_all, labels = labels_all) +
  scale_y_continuous(breaks = pretty(c(y_min, y_max), n = 6)) +
  theme_minimal() +
  theme(
    axis.title = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 8),
    plot.background = element_rect(color = "black", linewidth = 0.5)
  )

# --- Combinar principal + zoom ---
final_pib_plot <- ggdraw() +
  draw_plot(p_pib_main) +
  draw_plot(p_pib_zoom, x = 0.10, y = 0.45, width = 0.38, height = 0.38)

# --- Mostrar ---
final_pib_plot

