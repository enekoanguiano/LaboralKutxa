############################### MODELO AUTO ARIMA ##############################

# --------------- 1. TRAIN Y TEST
PIB_train <- window(PIB_ts_trimestral_limpia, start = c(2018,1), end = c(2021,4))
PIB_test  <- window(PIB_ts_trimestral_limpia, start = c(2022,1), end = c(2022,2))

#-------------- 2. TRANSFORMACIONES Y GUARDAMOS VALORES NECESARIOS PARA REVERTIR
# TRANSFORMACIONES
tsdisplay(PIB_train)
lamda <- BoxCox.lambda(PIB_train)
pib_boxcox_train <- BoxCox(PIB_train, lamda)
tsdisplay(pib_boxcox_train)
pib_diff4_train  <- diff(pib_boxcox_train, lag = 4)
tsdisplay(pib_diff4_train)
pib_ts_2_train <- diff(pib_diff4_train)
tsdisplay(pib_ts_2_train)
test_estacionaria(pib_ts_2_train)

# VALORES QUE TENEMOS QUE GUARDAR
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
pred_rev1 <- diffinv(pred_trans_mean, differences = 1, xi = last_diff4_value)
pred_rev1 <- pred_rev1[-1]  # eliminar el valor inicial que diffinv agrega

# Revertir la diferencia estacional (lag = 4)
pred_rev2 <- diffinv(pred_rev1, lag = 4, differences = 1, xi = last_4_boxcox)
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
tsdisplay(pib_ts_2_train) # vemos que corta el ACF en lag = 4 y que a partir de ahi 
# van bajando, al igual que PACF 
# y como hemos diferneciado dos veces elegimos el modelo Arima (4,2,4)

modelo_PIB_manual <- Arima(pib_ts_2_train,
                           order = c(1,0,0),
                           seasonal = list(order = c(0,0,0),
                           period = 4))
summary(modelo_PIB_manual)
checkresiduals(modelo_PIB_manual)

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
    title = "Serie temporal original y predicciones con el modelo ARIMA (4,2,4)",
    y = "PIB")  +
   theme(legend.position = "none")


############################### MODELO SARIMA ##################################
# ---------- 1. modelo ---------- #
modelo_PIB_sarima <- auto.arima(pib_ts_2_train, seasonal = T)
summary(modelo_PIB_sarima)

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
checkresiduals(pred_PIB_sarima_revertido)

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
tabla_comparativa_pib <- cbind(tabla_comparativa_pib,AICc,BIC)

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









