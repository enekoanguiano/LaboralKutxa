############################### MODELO AUTO ARIMA ##############################

# --------------- 1. TRAIN Y TEST
PIB_train <- window(PIB_ts_trimestral_limpia, start = c(2018,1), end = c(2021,4))
PIB_test  <- window(PIB_ts_trimestral_limpia, start = c(2022,1), end = c(2022,2))

#-------------- 2. TRANSFORMACIONES Y GUARDAMOS VALORES NECESARIOS PARA REVERTIR
# TRANSFORMACIONES
tsdisplay(PIB_train) # varianza, estacionalidad y tendencia

# 1. varianza
lamda <- BoxCox.lambda(PIB_train)
pib_boxcox_train <- BoxCox(PIB_train, lamda)
tsdisplay(pib_boxcox_train)

# 2. tendencia
pib_diff4_train  <- diff(pib_boxcox_train) # todavia tiene tendencia
tsdisplay(pib_diff4_train)# todavia tiene tendencia
tsdisplay(diff(diff(pib_diff4_train))) #mejor

# 3. estacionalidad
tsdisplay(diff(diff(pib_boxcox_train,lag=4))) # le hemos quitado la estacionalidad

# pasamos el test y guardamos
pib_ts_2_train <- diff(diff(pib_boxcox_train,lag=4))
pib_ts_2_train 
test_estacionaria(pib_ts_2_train)

# VALORES QUE TENEMOS QUE GUARDAR
pib_boxcox_train
pib_diff4_train <- diff(pib_boxcox_train,lag=4)
last_diff4_value <- tail(pib_diff4_train, 1)   # para revertir diff no estacional
last_4_boxcox    <- tail(pib_boxcox_train, 4)  # para revertir diff estacional

# ------------------- 3. MODELO AUTO ARIMA (sin estacionalidad) 
modelo_auto_PIB <- auto.arima(
  pib_ts_2_train,
 seasonal = FALSE)
summary(modelo_auto_PIB)
n <- checkresiduals(modelo_auto_PIB) 
if (n$p.value>0.05){
  print("No se rechaza la hipotesis nula (los residuos son ruido blanco)")
} else{
  print("Se rechaza la hipotesis nula")
}

# ----------------- 4. PREDICCIONES
pred_PIB_auto <- forecast(modelo_auto_PIB, 
                          h = length(PIB_test),
                          level = 90)
autoplot(pred_PIB_auto)
# ExtraeMOS las predicciones del modelo
pred_trans_mean <- pred_PIB_auto$mean

# ------------------ 5. REVERTIMOS LAS PREDICCIONES
# revertimos la diferencia no estacional 
pred_rev1 <- diffinv(pred_trans_mean,
                     differences = 1, 
                     xi = last_diff4_value)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, 
                     lag = 4, 
                     differences = 1, 
                     xi = last_4_boxcox)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
pred_PIB_original <- InvBoxCox(pred_rev2, lamda)


# -------------------- 6. CALCULAMOS ACCURACY Y PLOTEAMOS
accuracy(pred_PIB_original , PIB_test)
checkresiduals(modelo_auto_PIB)
autoplot(PIB_ts_trimestral_limpia) + autolayer(ts(pred_PIB_original, 
                                                      start=c(2022,1),
                                                      frequency = 4,
                                                      end = c(2022,2)))



############################## MODELO ARIMA ####################################
# -------------------- 1. ELEGIMOS PARAMETROS
tsdisplay(pib_ts_2_train) 

modelo_PIB_manual <- Arima(pib_ts_2_train,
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

# ------------ 2. PREDICCIONES --------- #
prediccion_PIB_manual <- forecast(modelo_PIB_manual,
                                  h = length(PIB_test), 
                                  level = 90)


#------------- 3. REVERTIMOS -------- #
# Revertir la diferencia regular
pred_rev1 <- diffinv(prediccion_PIB_manual$mean,
                     differences = 1, 
                     xi = last_diff4_value)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1,
                     lag = 4, 
                     differences = 1,
                     xi = last_4_boxcox)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
pred_PIB_manual_revertido <- InvBoxCox(pred_rev2, lamda)


# ------ 4. ACCURACY Y PLOTEAMOS ------ #
accuracy(pred_PIB_manual_revertido, PIB_test) #mejores resultados que auto arima
checkresiduals(modelo_auto_PIB)

autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_PIB_manual_revertido, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,2)),
               size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo ARIMA (1,0,0)",
    y = "PIB")  +
   theme(legend.position = "none")


############################### MODELO SARIMA ##################################
# ---------- 1. modelo ---------- #
modelo_PIB_sarima <- auto.arima(pib_ts_2_train, seasonal = T)
summary(modelo_PIB_sarima)
checkresiduals(modelo_PIB_sarima)
n <- checkresiduals(modelo_PIB_sarima)
if (n$p.value>0.05){
  print("No se rechaza la hipotesis nula (los residuos son ruido blanco)")
} else{
  print("Se rechaza la hipotesis nula")
}

# ------------ 2. PREDICCIONES --------- #
prediccion_PIB_sarima <- forecast(modelo_PIB_sarima,
                                  h = length(PIB_test), 
                                  level = 90)

#------------- 3. REVERTIMOS -------- #
# Revertir la diferencia regular
pred_rev1 <- diffinv(prediccion_PIB_sarima$mean,
                     differences = 1, 
                     xi = last_diff4_value)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1,
                     lag = 4, 
                     differences = 1,
                     xi = last_4_boxcox)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
pred_PIB_sarima_revertido <- InvBoxCox(pred_rev2, lamda)


# ------ 4. ACCURACY Y PLOTEAMOS ------ #
accuracy(pred_PIB_sarima_revertido, PIB_test) #mejores resultados que auto arima

autoplot(PIB_ts_trimestral_limpia, size = 0.6) +
  autolayer(ts(pred_PIB_sarima_revertido, 
               start=c(2022,1),
               frequency = 4,
               end = c(2022,2)),
            size = 0.8) +
  theme_minimal() + labs(
    title = "Serie temporal original y predicciones con el modelo SARIMA",
    y = "PIB")  +
  theme(legend.position = "none")


############## COMPARACION DE MODELOS ARIMA, SARIMA Y AUTO ARIMA ###############

# ------------------- TABLA COMPARATIVA
accuracy_auto_arima <- accuracy(PIB_test, pred_PIB_original)
accuracy_arima <- accuracy(PIB_test,pred_PIB_manual_revertido)
accuracy_sarima <- accuracy(PIB_test,pred_PIB_sarima_revertido)

tabla_comparativa_pib <- rbind(accuracy_auto_arima,
                               accuracy_arima,
                               accuracy_sarima)

rownames(tabla_comparativa_pib) <- c("Modelo auto arima (0,1,0)",
                                     "Modelo Arima (1,0,0)(0,0,0)[4]",
                                     "Modelo Sarima(0,1,0)")
# vamos a añadir también los coeficientes AICc y BIC de cada modelo
modelo_auto_PIB #AICc=-170.58   BIC=-170.78
modelo_PIB_manual #AICc=-185.82   BIC=-188.05
modelo_PIB_sarima # AICc=-170.58   BIC=-170.78

AICc <- c(-170.58,-185.82, -170.58)
BIC <- c(-170.78,-188.05,-170.78)
tabla_comparativa_pib <- cbind(tabla_comparativa_pib,AICc,BIC) # ELEGIMOS MODELO ARIMA

# ----------------- GRAFICAMOS (PROBLEMA, NO SALE EL AUTO.ARIMA())
autoplot(PIB_ts_trimestral_limpia, colour = "grey",
         size = 0.5) +
  autolayer(ts(pred_PIB_original, start=c(2022,1),
               frequency = 4,
               end = c(2022,2)), series = "Modelo auto.arima",
            size = 0.8) +
  autolayer(ts(pred_PIB_manual_revertido,start=c(2022,1),
               frequency = 4,
               end = c(2022,2)), series="Modelo arima",
            size = 0.8) +
  autolayer(ts(pred_PIB_sarima_revertido,start=c(2022,1),
               frequency = 4,
               end = c(2022,2)), series="Modelo sarima",
            size = 0.8) +
  ggtitle("Comparación de ajustes al PIB") +
  ylab("PIB") + xlab("Tiempo") +
  guides(colour=guide_legend(title="Modelos")) + theme_minimal()


##################### CON EL MODELO, PREDECIMOS PIB 2022 Q3 Y Q4 ###############
# el modelo elegido va a ser Modelo Arima (1,0,0)(0,0,0)[4]
pib_train_definitivo <- window(PIB_ts_trimestral_limpia, start = c(2018,2),
                               end = c(2022,2))
modelopib <- Arima(pib_train_definitivo,
                   h = 2,
                   order = c(1,0,0),
                   seasonal = list(order = c(0,0,0),
                                   period = 4))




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

st_m_train <- window(stock_market_ts_trimestral_limpia, start = c(2018,1), end = c(2021,4))
st_m_test  <- window(stock_market_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))
 
ms_train <- window(money_supply_ts_trimestral_limpia, start = c(2018,1), end = c(2021,4))
ms_test  <- window(money_supply_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))
 
un_train <- window(unempoloyment_ts_trimestral_limpia, start = c(2018,1), end = c(2021,4))
un_test  <- window(unempoloyment_ts_trimestral_limpia, start = c(2022,1), end = c(2022,3))


# ------------------------------------------------------------------------------
#                         convertimos estacionaria
# ------------------------------------------------------------------------------
# 1. stock market
tsdisplay(st_m_train) # sobre todo tiene tendencia
autoplot(decompose(st_m_train)) # no tiene estacionalidad fuerte
var(decompose(st_m_train)$seasonal) / var(decompose(st_m_train)$x)
# 0.002496544 valor muy bajo --> indica que no tiene apenas estacionalidad

# 1. varianza
tsdisplay(log(st_m_train)) # no hay diferencia, no tiene varianza

# 2. tendencia
tsdisplay(diff(st_m_train)) # aun tiene tendencia
tsdisplay(diff(diff(st_m_train))) # observamos que apenas tiene tendencia
autoplot(decompose(diff(diff(st_m_train))))

# pasamos el test
test_estacionaria(diff(diff(st_m_train))) #pasa dos tests
# guardamos
st_train_estacionaria <- diff(diff(st_m_train))

# 2. MONEY SUPPLY
tsdisplay(ms_train) # alta tendencia, no parece tener ni estacionalidad ni varianza
autoplot(decompose(ms_train)) 
var(decompose(ms_train)$seasonal) / var(decompose(ms_train)$x)
#  7.40374e-05 valor muy bajo --> indica que no tiene apenas estacionalidad

# 1. quitamos tendencia --> diferenciamos 
tsdisplay(diff(ms_train)) # aun tiene tendencia, volvemos a diferenciar
tsdisplay(diff(ms_train,2)) # quitamos tendencia 

# pasamos el test --> pasa dos tests
test_estacionaria(diff(diff(ms_train)))
# guardamos
ms_train_estacionaria <- diff(diff(ms_train))

# UNEMPLOYMENT RATE
tsdisplay(un_train)
autoplot(decompose(un_train)) # alta estacionalidad y tendencia al final
var(decompose(un_train)$seasonal) / var(decompose(un_train)$x)
# 0.2150897 valor alto, tiene estacionalidad en lag = 4

# 1. varianza 
tsdisplay(log(un_train)) # no hay diferencia, no tiene varianza

# 2. tendencia
tsdisplay(diff(un_train)) # le hemos quitado tendencia

# 3. estacionalidad
gglagplot(un_train)
gglagplot(diff(un_train)) #entre lag = 2 y lag=4
tsdisplay(diff(un_train))
tsdisplay(diff(un_train,lag=4))
tsdisplay(diff(un_train,lag=2)) # mejor

# probamos diferenciando
tsdisplay(diff(diff(un_train,lag=2))) # no hay mejora y no pasa el test estacionario
test_estacionaria(diff(un_train,lag=2)) 

# pasamos test
test_estacionaria(diff(un_train,lag=2)) # pasa dos tests

# guardamos
un_train_estacionario <- diff(un_train,lag=2)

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

# quitamos valores que no hay en PIB en las variables exogenas (quitamos los valores anteriores de 2019 Q2)
variables_exo_train <- window(variables_exo_train, start = c(2019,2))


# test
variables_exo_test <- cbind(st_m_test,
                            ms_test,
                            un_test)
# Reordenar y asegurar nombres
colnames(variables_exo_test) <- colnames(variables_exo_train)


# ------------------------------------------------------------------------------
#                         creamos modelo arimax
# ------------------------------------------------------------------------------
arimax_pib <- auto.arima(pib_ts_2_train, xreg = variables_exo_train)
forecast_pib_arimax<- forecast(arimax_pib, 
                               xreg= variables_exo_test,
                               h = length(pib_test), 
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
pred_rev1 <- diffinv(prediccion_PIB_sarima$mean,
                     differences = 1, 
                     xi = last_diff4_value)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1,
                     lag = 4, 
                     differences = 1,
                     xi = last_4_boxcox)
pred_rev2 <- pred_rev2[-(1:4)]  # eliminar los valores iniciales (4)

# Revertir el Box-Cox
pred_PIB_sarima_revertido <- InvBoxCox(pred_rev2, lamda)





