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

################################ MODELOS PARA IPC ##############################
# Paleta de colores
colores_laboral_kutxa <- c("Verde" = "#84BD00", "Magenta" = "#9B2D20", "Morado" = "#5F1F5E")
setwd(".\\Datos")
PIB_ts_trimestral_limpia <- readRDS("DatosTransformados\\PIB_ts_trimestral_limpia.rds")
IPC_ts_trimestral_limpia <- readRDS("DatosTransformados\\IPC_ts_trimestral_limpia.rds")
money_supply_ts_trimestral_limpia <- readRDS("DatosTransformados\\money_supply_ts_trimestral_limpia.rds")
stock_market_ts_trimestral_limpia <- readRDS("DatosTransformados\\stock_market_ts_trimestral_limpia.rds")
unempoloyment_ts_trimestral_limpia <- readRDS("DatosTransformados\\unempoloyment_ts_trimestral_limpia.rds")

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



############################ AUTO ARIMA ########################################

# --------------- 1. TRAIN Y TEST
ipc_train <- window(IPC_ts_trimestral_limpia, start = c(2012,1), end = c(2021,4))
ipc_test  <- window(IPC_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))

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
               end = c(2022,3)),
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
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMA(3,0,0)(0,1,0)[4]",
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
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo SARIMA",
    y = "PIB")  +
  theme(legend.position = "none")


########################### CROSS VALIDATION ###################################
#-------------------------------------------------------------------------------
#                CREAMOS FUNCION QUE CALCULE RMSE DIRECTAMENTE CON TSCV
# ------------------------------------------------------------------------------
f_cross_validation_general <- function(serie_temporal, f_modelo, h = 2, nombre = "Modelo") {
  errores <- forecast::tsCV(serie_temporal, f_modelo, h = h)
  rmse <- sqrt(colMeans(errores^2, na.rm = TRUE)) 
  data.frame(Modelo = nombre,
             Horizonte = 1:h,
             RMSE = rmse)
}

#-------------------------------------------------------------------------------
#                          AUTO ARIMA (SIN ESTACIONALIDAD)
# ------------------------------------------------------------------------------
f_autoarima <- function(x, h) {
  modelo <- forecast::auto.arima(x, seasonal = FALSE)
  forecast(modelo, h = h)
}



#-------------------------------------------------------------------------------
#                           ARIMA (MISMOS PARAMETROS)
# ------------------------------------------------------------------------------
f_arima_ipc <- function(x, h) {
  modelo <- forecast::Arima(x, order = c(3,0,0),
                            seasonal = list(order = c(0,1,0), period = 4))
  forecast(modelo, h = h)
}



#-------------------------------------------------------------------------------
#                          AUTO ARIMA (CON ESTACIONALIDAD)
# ------------------------------------------------------------------------------
f_autoarima_est <- function(x, h) {
  modelo <- forecast::auto.arima(
    x,
    seasonal = TRUE,
    stepwise = FALSE,
    approximation = FALSE
  )
  forecast(modelo, h = h)
}

#-------------------------------------------------------------------------------
#                               COMPARACION DE RMSE 
# ------------------------------------------------------------------------------
rmse_auto_ipc  <- f_cross_validation_general(ipc_ts_estacionaria, 
                                 f_autoarima,
                                 h = 2,
                                 nombre = "auto.arima")
rmse_arima_ipc <- f_cross_validation_general(ipc_ts_estacionaria,
                                             f_arima_ipc,  
                                             h = 2,
                                             nombre = "ARIMA")
rmse_sarima_ipc <- f_cross_validation_general(ipc_ts_estacionaria, 
                                              f_autoarima_est,   
                                              h = 2, 
                                              nombre = "SARIMA")

rmse_total_ipc <- rbind(rmse_auto_ipc, rmse_arima_ipc, rmse_sarima_ipc)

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
#        STOCK MARKET 
tsdisplay(st_m_train) # sobre todo tiene tendencia

# 1. varianza
tsdisplay(log(st_m_train)) # quitamos varianza 

# 2. tendencia
tsdisplay(diff(st_m_train)) # aun tiene tendencia
tsdisplay(diff(diff(st_m_train))) # observamos que apenas tiene tendencia
autoplot(decompose(diff(diff(st_m_train))))

# probamos con logaritmo para quitarle la varianza y tendencia 
tsdisplay(diff(log(st_m_train))) # asi lo conseguimos 
tsdisplay(diff(diff(log(st_m_train)))) # asi quitamos la tendencia y la varianza pero con una diferencia es suficiente

# 3. estacionalidad
autoplot(decompose(st_m_train)) # no tiene estacionalidad fuerte
var(decompose(st_m_train)$seasonal) / var(decompose(st_m_train)$x)
# 0.002496544 valor muy bajo --> indica que no tiene apenas estacionalidad

# pasamos el test
test_estacionaria(diff(log(st_m_train))) #pasa los tres tests
# guardamos
st_train_estacionaria <- diff(log(st_m_train))

#          MONEY SUPPLY
tsdisplay(ms_train) # alta tendencia, no parece tener ni estacionalidad ni varianza

# 1. varianza
tsdisplay(log(ms_train))

# 2. tendencia
# diferenciamos para quitarle la tendencia
tsdisplay(diff(ms_train)) # aun tiene tendencia pero vemos que tambien tiene estacionalidad al diferenciarlo 

# 3. estacionalidad
tsdisplay(diff(ms_train,lag=4))
tsdisplay(diff(diff(ms_train,lag=4))) # observamos que apenas tiene tendencia y se ha conseguido obtener ruido blanco

# pasamos el test
test_estacionaria(diff(diff(ms_train,lag=4))) #pasa dos tests
# guardamos
ms_train_estacionaria <- diff(diff(ms_train,lag=4))

#        UNEMPLOYMENT RATE
tsdisplay(un_train)

# 1.varianza
tsdisplay(log(un_train))

# 2. tendencia 
tsdisplay(diff(log(un_train)))
tsdisplay(diff(un_train)) # lag fuerte

# 3. Estacionalidad
# quitamos estacionalidad
autoplot(decompose(un_train)) # alta estacionalidad y tendencia al final
var(decompose(un_train)$seasonal) / var(decompose(un_train)$x)
# 0.2150897 valor alto, tiene estacionalidad en lag = 4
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
start(ipc_ts_estacionaria)

# quitamos valores que hay en variables exogenas pero no en ipc 
ipc_ts_estacionaria_arimax <- window(ipc_ts_estacionaria, start = c(2013,2))

# test
variables_exo_test <- cbind(st_m_test,
                            ms_test,
                            un_test)
# Reordenar y asegurar nombres
colnames(variables_exo_test) <- colnames(variables_exo_train)


# ------------------------------------------------------------------------------
#                      creamos modelo arimax con auto arima
# ------------------------------------------------------------------------------
arimax_ipc <- auto.arima(ipc_ts_estacionaria_arimax, xreg = variables_exo_train)


# HAY QUE REVERTIR LOS DE TEST PERO COMO AL DIFERNCIARLO PERDEMOS VALORES,
# JUNTAMOS CON LOS VALORES FALTANTES DEL TRAIN
# 1. stock market: diff(log(st_m_train))

st_m_full <- ts(c(tail(st_m_train, 1), st_m_test),
                start = start(tail(st_m_train, 1)),
                frequency = 4)
st_m_test_est <- diff(log(st_m_full))
st_m_test_est <- window(st_m_test_est, start = c(2022,1), end = c(2022,3))


# 2. money supply : diff(diff(ms_train,lag=4))) --> juntamos con ultimos dos valores también 
ms_full <- ts(c(tail(ms_train,6), ms_test),
              start = start(tail(ms_train, 6)),
              frequency = 4)
ms_test_est <- diff(diff(ms_full, lag = 4))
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

# ------------------------------------------------------------------------------
#                         PREDICCIONES + REVERTIMOS
# ------------------------------------------------------------------------------

forecast_ipc_arimax<- forecast(arimax_ipc, 
                               xreg= variables_exo_test_est,
                               h = length(ipc_test), 
                               level = 90)

forecast_ipc_arimax$mean
checkresiduals(arimax_ipc)

# revertimos:
pred_arimax_ori_IPC <- diffinv(forecast_ipc_arimax$mean,
                               differences = 2,
                               xi = tail(ipc_train,2))

pred_arimax_auto_IPC <- pred_arimax_ori_IPC[-c(1:2)]

# ------------------------------------------------------------------------------
#                         ACCURACY + GRAFICO
# ------------------------------------------------------------------------------
accuracy(pred_arimax_auto_IPC,ipc_test)
grafico_arimax_auto_ipc <- autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_arimax_auto_IPC, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMAX (auto) IPC",
    y = "IPC")  +
  theme(legend.position = "none")


############################## ARIMAX CON ARIMA ################################
# ------------------------------------------------------------------------------
#                creamos modelo arimax con arima (mismos parametros)
# ------------------------------------------------------------------------------
arimax_ipc_arima <- Arima(ipc_ts_estacionaria_arimax, order = c(3,0,0),
                          seasonal= list(order = c(0,1,0),period=4),
                          xreg = variables_exo_train)


forecast_ipc_arimax_arima <- forecast(arimax_ipc_arima, 
                                      xreg= variables_exo_test_est,
                                      h = length(ipc_test), 
                                      level = 90)

predicciones_arimax_arima_ipc <- forecast_ipc_arimax_arima$mean
checkresiduals(arimax_ipc_arima)

# ------------------------------------------------------------------------------
#                             REVERTIMOS + GRAFICAMOS 
# ------------------------------------------------------------------------------

# revertimos:
pred_arimax_arima_IPC <- diffinv(predicciones_arimax_arima_ipc,
                               differences = 2,
                               xi = tail(ipc_train,2))

pred_arimax_arima_IPC <- pred_arimax_arima_IPC[-c(1:2)]

# accuracy
accuracy(ipc_test,pred_arimax_arima_IPC)

# graficamos
autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_arimax_arima_IPC, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMAX (ARIMA) IPC",
    y = "IPC")  +
  theme(legend.position = "none")



################################ MODELOS VAR ###################################
# PARA VARS JUNTAMOS TODOS LOS DATOS EN UN MISMO DF

df_vars <- cbind(ipc_ts_estacionaria_arimax,variables_exo_train)
df_vars <- data.frame(lapply(df_vars, as.numeric))
df_vars <- as.matrix(df_vars)

# seleccionamos p optimo
VARselect(df_vars, lag.max = 3, type = "none") 

# ------------------------------------------------------------------------------
#                                modelo
# ------------------------------------------------------------------------------
modelo_var_ipc <- VAR(df_vars, p = 2, type = "none")
summary(modelo_var_ipc)


# verificamos autocorrelacion y estabilidad
serial.test(modelo_var_ipc, lags.pt = 10, type = "PT.asymptotic")
stability(modelo_var_ipc)

# ------------------------------------------------------------------------------
#                               predicciones
# ------------------------------------------------------------------------------

# predicción VAR con horizonte igual al tamaño del test
pred_var_ipc <- predict(modelo_var_ipc, n.ahead = length(ipc_test), ci = 0.90)

# ver resultados
pred_var_ipc
predicciones_vars_ipc <- pred_var_ipc$fcst$ipc_ts_estacionaria_arimax
predicciones_vars_ipc <- predicciones_vars_ipc[, "fcst"]

# ------------------------------------------------------------------------------
#                                 revertimos
# ------------------------------------------------------------------------------

pred_vars_IPC <- diffinv(predicciones_vars_ipc,
                                 differences = 2,
                                 xi = tail(ipc_train,2))

pred_vars_IPC <- pred_vars_IPC[-c(1:2)]


# ------------------------------------------------------------------------------
#                         accuracy y graficamos
# ------------------------------------------------------------------------------
accuracy(pred_vars_IPC,ipc_test)
autoplot(IPC_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_vars_IPC, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,3)),
            size = 1) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo VARS",
    y = "PIB")  +
  theme(legend.position = "none")


############################# ELEGIMOS MEJOR MODELO ############################

# ------------------------------------------------------------------------------
#                               TABLA COMPARATIVA
# ------------------------------------------------------------------------------
accuracy_auto_arima_ipc <- accuracy(ipc_test, pred_original)
accuracy_arima_sarima_ipc <- accuracy(ipc_test,pred_manual_ori_IPC)
accuracy_sarima_ipc <- accuracy(ipc_test,pred_sarima_ori_IPC)
accuracy_arimax_auto_ipc <- accuracy(pred_arimax_auto_IPC, ipc_test) [,-c(6,7)]
accuracy_arimax_arima_ipc <- accuracy(pred_arimax_arima_IPC, ipc_test)[,-c(6,7)]
accuracy_vars_ipc <- accuracy(pred_vars_IPC,ipc_test) [,-c(6,7)]

tabla_comparativa_ipc <- rbind(accuracy_auto_arima_ipc,
                               accuracy_arima_sarima_ipc,
                               accuracy_sarima_ipc,
                               accuracy_arimax_auto_ipc,
                               accuracy_arimax_arima_ipc,
                               accuracy_vars_ipc)

rownames(tabla_comparativa_ipc) <- c("Modelo auto arima (3,0,0)",
                                     "Modelo Sarima manualmente (3,0,0)(0,1,0)[4]",
                                     "Modelo Sarima(0,0,2)(2,0,0)[4]",
                                     "Modelo arimax auto",
                                     "Modelo Arimax(3,0,0)(0,1,0)[4]",
                                     "Modelo Vars")
# vamos a añadir también los coeficientes AICc y BIC de cada modelo
modelo_auto_IPC #AICc=93.32   BIC=98.66
modelo_IPC_manual #AICc=96.85   BIC=101.57
modelo_IPC_sarima # AICc=89.73   BIC=96.04
arimax_ipc #AICc=82.33   BIC=89.23
arimax_ipc_arima #AICc=93.33   BIC=98.5
str(modelo_var_ipc)
summary(modelo_var_ipc)

AICc <- c(93.32,96.85, 89.73,82.33,93.33,0)
BIC <- c(98.66,101.57,96.04,89.23,98.5,0)
tabla_comparativa_ipc <- cbind(tabla_comparativa_ipc,AICc,BIC) # ELEGIMOS MODELO ARIMA

# ------------------------------------------------------------------------------
#                    TABLA VISUAL DE MAPE, AICC, BIC
# ------------------------------------------------------------------------------

# Seleccionar solo las columnas que te interesan
tabla_comparativa_ipc <- as.data.frame(tabla_comparativa_ipc)
tabla_comparativa_ipc$Modelo <- rownames(tabla_comparativa_ipc)
tabla <- tabla_comparativa_ipc[, c("Modelo", "MAPE", "AICc", "BIC")]

tabla <- tabla_comparativa_ipc[, c("MAPE", "AICc", "BIC")]

# Crear una columna con el nombre de los modelos si no está como columna
tabla$Modelo <- rownames(tabla_comparativa_ipc)

# Reordenar columnas para que el modelo aparezca primero
tabla <- tabla[, c("Modelo", "MAPE", "AICc", "BIC")]

# Crear la tabla con gt
gt_tabla <- tabla %>%
  gt() %>%
  tab_header(
    title = md("**Comparativa de Modelos ARIMA / ARIMAX / VARS**"),
    subtitle = "Indicadores: MAPE, AICc y BIC"
  ) %>%
  fmt_number(
    columns = c(MAPE, AICc, BIC),
    decimals = 3
  ) %>%
  data_color(
    columns = c(MAPE, AICc, BIC),
    colors = scales::col_numeric(
      palette = c("#00BFC4", "#F8766D", "#7CAE00"), # tu paleta aquí 💅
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

# COMO LOS MEJORES PARAMETROS SON LOS DE ARIMA y ARIMAX CON ARIMA, LOS GRAFICAMOS
# PARA VER CUAL SE AJUSTA MEJOR
autoplot(IPC_ts_trimestral_limpia, colour = "grey2",
         size = 0.5) +
  autolayer(ts(pred_manual_ori_IPC, start=c(2022,1),
               frequency = 4,
               end = c(2022,3)), series = "Modelo arima",
            size = 0.8) +
  autolayer(ts(pred_arimax_arima_IPC,start=c(2022,1),
               frequency = 4,
               end = c(2022,3)), series="Modelo arimax arima",
            size = 0.8) +
  theme_minimal()

# el modelo arima capta mejor la tendencia, arima arima lo suaviza más, por lo que
# elegimos el modelo arima



############################ PREDICCIONES REALES ###############################
# elegimos el modelo arima con estacionalidad (sarima) ya que tiene los mejores
# parametros --> aplicamos el mismo proceso que para la validacion

# 1. CONVERTIMOS A ESTACIONARIA
IPC_ts_entero_estacionario <- diff(diff(IPC_ts_trimestral_limpia))

# 2. CREAMOS MODELO 
modelo_IPC <- Arima(IPC_ts_entero_estacionario, order = c(3,0,0),
                           seasonal= list(order = c(0,1,0),period=4))

summary(modelo_IPC)
checkresiduals(modelo_IPC)

# 3. PREDICCIONES 
forecast_IPC <- forecast(modelo_IPC,
                                  h = 1, 
                                  level = 90)


# 4. REVERTIMOS

prediccion_IPC <- diffinv(forecast_IPC$mean, 
                               differences = 2, 
                               lag=1,
                               xi = tail(IPC_ts_trimestral_limpia,2))

prediccion_IPC <- prediccion_IPC[-c(1,2)]

# 5. CALCULAMOS LOS LIMITES INFERIORES Y SUPERIORES
limite_inferior <- diffinv(forecast_IPC$lower[1], 
                           differences = 2, 
                           lag=1,
                           xi = as.numeric(tail(IPC_ts_trimestral_limpia,2)))
limite_inferior <- limite_inferior[-c(1,2)]

limite_superior <- diffinv(forecast_IPC$upper[1], 
                           differences = 2, 
                           lag=1,
                           xi = as.numeric(tail(IPC_ts_trimestral_limpia,2)))

limite_superior <- limite_superior[-c(1,2)]

# --- GRÁFICO ---

# Eje de tiempo de la serie
tiempo_hist <- time(IPC_ts_trimestral_limpia)

# Próximo trimestre correctamente ubicado (Q+1)
delta_t <- 1/4
tiempo_pred <- tail(tiempo_hist, 1) + delta_t

# Gráfico base
plot(IPC_ts_trimestral_limpia,
     type="l", col="black", lwd=2,
     xlab="Tiempo (Años)", ylab="IPC",
     main="IPC: Predicción y Límites (Q4 2022)",
     ylim=c(min(IPC_ts_trimestral_limpia, limite_inferior)*0.98, 165),
     xlim=c(floor(min(tiempo_hist)), 2024),
     xaxt="n")

# Eje X hasta 2024
axis(1, at=seq(floor(min(tiempo_hist)), 2024, by=1), las=2)

# --- Predicción: punto azul + etiqueta ---
points(tiempo_pred, prediccion_IPC, col="blue", pch=19, cex=1.8)
text(tiempo_pred, prediccion_IPC,
     labels = round(prediccion_IPC,2),
     pos = 3, col="blue", font=2)

# --- Límites como líneas horizontales en rojo ---
abline(h = limite_inferior, col="red", lwd=2, lty=2)
abline(h = limite_superior, col="red", lwd=2, lty=2)

# --- Etiquetas de límites desplazadas para no superponer ---
text(tiempo_pred - 10, limite_inferior,
     labels = round(limite_inferior,2),
     pos = 1, col="red", font=2)

text(tiempo_pred - 10, limite_superior,
     labels = round(limite_superior,2),
     pos = 3, col="red", font=2)

# Leyenda
# legend("topleft",
#        legend=c("Serie histórica","Predicción","Límite Inf.","Límite Sup."),
#        col=c("black","blue","red","red"),
#        lty=c(1,0,2,2), pch=c(NA,19,NA,NA),
#        bty="n", lwd=c(2,NA,2,2))




