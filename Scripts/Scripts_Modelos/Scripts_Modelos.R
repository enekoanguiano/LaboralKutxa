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

# 2. CARGAMOS DATOS
setwd(".\\Datos")
pib_ipc_paises <- read.csv("pib_ipc_paises_punto2.csv")
variables_exogenas <- read_excel("exogenas_paises_punto2.xlsx")

# 3. ANALIZAMOS TIPOLOGIA DE DATOS
str(pib_ipc_paises)
summary(pib_ipc_paises)
pib_ipc_paises$Country <- as.factor(pib_ipc_paises$Country)
str(variables_exogenas)
variables_exogenas$Country <- as.factor(variables_exogenas$Country)
summary(variables_exogenas)  # pasamos a numerico las variables
variables_exogenas$`Money supply billion currency units` <- as.numeric(variables_exogenas$`Money supply billion currency units`)
variables_exogenas$`Unemployment rate percent` <- as.numeric(variables_exogenas$`Unemployment rate percent`)
variables_exogenas$`Stock market index` <- as.numeric(variables_exogenas$`Stock market index`)

# 4. FILTRAMOS POR CANADA
# ---- FICHERO PIB IPC
pib_ipc_canada <- pib_ipc_paises %>% filter(Country == "Canada")
# quitamos la columna de continent
pib_ipc_canada <- pib_ipc_canada[,-c(2,3)]

# - tenemos la columna del PIB trimestral y del IPC mensual --> pasaremos todo a trimestral

# ---- FICHERO VARIABLES EXOGENAS
variables_exogenas_canada <- variables_exogenas %>% 
  filter(Country == "Canada")
summary(variables_exogenas_canada)



# 5. INTRODUCIMOS LOS DATOS FALTANTES PARA POSTERIORMENTE HACER UNA CORRECTA PREDCCIÓN

# Unemployment rate
variables_exogenas_canada$`Unemployment rate percent`[variables_exogenas_canada$Year == 2022 & variables_exogenas_canada$Month == 7]<- 4.8
variables_exogenas_canada$`Unemployment rate percent`[variables_exogenas_canada$Year == 2022 & variables_exogenas_canada$Month == 8]<- 5.2
variables_exogenas_canada$`Unemployment rate percent`[variables_exogenas_canada$Year == 2022 & variables_exogenas_canada$Month == 9]<- 5.1

# Money supply
variables_exogenas_canada$`Money supply billion currency units`[
  variables_exogenas_canada$Year == 2022 & variables_exogenas_canada$Month == 7
] <- 2381.771
variables_exogenas_canada$`Money supply billion currency units`[
  variables_exogenas_canada$Year == 2022 & variables_exogenas_canada$Month == 8
] <- 2374.736
variables_exogenas_canada$`Money supply billion currency units`[
  variables_exogenas_canada$Year == 2022 & variables_exogenas_canada$Month == 9
] <- 2392.172

# IPC
pib_ipc_canada$GDP.billion.currency.units[
  pib_ipc_canada$Year == 2022 & variables_exogenas_canada$Month == 9
] <- 753.062
# IPC
pib_ipc_canada$Consumer.Price.Index..CPI.[
  pib_ipc_canada$Year == 2022 & variables_exogenas_canada$Month == 8
] <- 152.1

pib_ipc_canada$Consumer.Price.Index..CPI.[
  pib_ipc_canada$Year == 2022 & variables_exogenas_canada$Month == 9
] <- 152.8


# 6. IGUALAMOS FRECUENCIAS PASANDO IPC A TRIMESTRAL CALCULANDO LA MEDIA
# juntamos la columna de year con month para poder calcular la media trimestral
pib_ipc_canada <- pib_ipc_canada %>%
  mutate(fecha = as.Date(paste(Year, Month, "01", sep = "-")))
summary(pib_ipc_canada)
str(pib_ipc_canada) # ahora ya esta en formato fecha

# # calculamos media

# IPC mensual
IPC_ts_mensual <- ts(pib_ipc_canada$Consumer.Price.Index..CPI., start = 1996,end = c(2022,7), frequency = 12)

# Pasar a trimestral promediando
IPC_ts_trimestral <- aggregate(IPC_ts_mensual, nfrequency = 4, FUN = mean)

# PIB: 
# serie temporal PIB
pib_trimestral <- na.omit(pib_ipc_canada$GDP.billion.currency.units)

PIB_ts_trimestral <- ts(pib_trimestral, start = c(1996, 1), frequency = 4)


# 6. PASAMOS A TRIMESTRAL LAS VARIABLES EXOGENAS CON DPLYR
# -- PASAMOS LA COLUMNA FECHA
variables_exogenas_canada <- variables_exogenas_canada %>%
  mutate(fecha = as.Date(paste(Year, Month, "01", sep = "-")))

# ---- VARIABLES EXOGENAS:  
# money supply esta mensualmente pero vamos a pasarlo a trimestral cogiendo el último valor
money_supply_trimestral <- variables_exogenas_canada %>% 
  filter(Month %in% c(3,6,9,12)) %>% 
  mutate(Trimestre = Month/3)

money_suppy_ts_trimestral <- ts(variables_exogenas_canada$`Money supply billion currency units`, start = 1996,end= 2022, frequency = 4)


# unemployment rate --> media
unempoloyment_ts_mensual <- ts(variables_exogenas_canada$`Unemployment rate percent`, start = 1996, frequency = 12)

# Pasar a trimestral promediando
unempoloyment_ts_trimestral <- aggregate(unempoloyment_ts_mensual, nfrequency = 4, FUN = mean)


# stock market --> coger ultimo mes
stock_market_trimestral <- variables_exogenas_canada %>% 
  filter(Month %in% c(3,6,9,12)) %>% 
  mutate(Trimestre = Month/3)

stock_market_ts_trimestral <- ts(variables_exogenas_canada$`Stock market index`, start = 1996,end= 2022, frequency = 4)


# 8. ANALIZAMOS VARIABLES (ESTACIONALIDAD, TENDENCIA ETC) --> EDA
# creamos una funcion para que nos grafique las series temporales
plot_ts_analysis <- function(serie, titulo="Serie temporal", desde=NULL) {
  # Si quieres recortar desde un año específico
  if(!is.null(desde)){
    serie <- window(serie, start=desde)
  }
  
  # Gráfico de serie temporal
  p1 <- autoplot(serie, colour="darkblue", size=1) +
    ggtitle(paste(titulo, "- Serie temporal")) +
    xlab("Tiempo") + ylab("Valores") +
    theme_minimal()
  
  # Gráfico estacional
  p2 <- ggseasonplot(serie, year.labels=TRUE, year.labels.left=FALSE) +
    ggtitle(paste(titulo, "- Gráfico estacional")) +
    ylab("Valores") + theme_minimal()
  
  # ACF
  p3 <- ggAcf(serie) + ggtitle(paste(titulo, "- ACF"))
  
  # PACF
  p4 <- ggPacf(serie) + ggtitle(paste(titulo, "- PACF"))
  
  # Mostrar en una cuadrícula
  grid.arrange(p1, p2, p3, p4, ncol=2)
}

# IPC
plot_ts_analysis(IPC_ts_trimestral, titulo="IPC Canadá", desde=c(2000,1))

# PIB
plot_ts_analysis(PIB_ts_trimestral, titulo="PIB Canadá", desde=c(2000,1))

# Money Supply
plot_ts_analysis(money_suppy_ts_trimestral, titulo="Money Supply Canadá", desde=c(2000,1))

# Unemployment Rate
plot_ts_analysis(unempoloyment_ts_trimestral, titulo="Unemployment Rate Canadá", desde=c(2000,1))

# Stock Market
plot_ts_analysis(stock_market_ts_trimestral, titulo="Stock Market Canadá", desde=c(2000,1))


# 9. MIRAMOS OUTLIERS Y LOS QUITAMOS SI HACE FALTA
# ----- IPC
tsoutliers(IPC_ts_trimestral) # detecta el outlier
tsclean(IPC_ts_trimestral)[106] # si es muy distinto al valor que teniamos, lo remplaza directamente
tsclean(IPC_ts_trimestral)-IPC_ts_trimestral # si da 0 es porque no lo ha remplazado, sino es que en el tsclean ha remplazado el valor

# Serie limpia
IPC_ts_trimestral_limpia <- tsclean(IPC_ts_trimestral) # no hay outliers

# Outliers detectados
outliers_df <- tsoutliers(IPC_ts_trimestral) %>% as.data.frame()

# Convertir índice a tiempo (año.trimestre en este caso)
outliers_df$time <- time(IPC_ts_trimestral)[outliers_df$index]

# Gráfico
autoplot(IPC_ts_trimestral_limpia, series="clean", color='red', lwd=0.9) +
  autolayer(IPC_ts_trimestral, series="original", color='gray', lwd=1) +
  geom_point(data = outliers_df, aes(x=time, y=replacements), col='blue') +
  labs(x = "Tiempo", y = "IPC Canadá (trimestral)") +
  theme_minimal()

# ---- PIB
tsoutliers(PIB_ts_trimestral) # detecta el outlier
tsclean(PIB_ts_trimestral)[c(51, 96, 98, 99)] # si es muy distinto al valor que teniamos, lo remplaza directamente
tsclean(PIB_ts_trimestral)-PIB_ts_trimestral # si da 0 es porque no lo ha remplazado, sino es que en el tsclean ha remplazado el valor

# Serie limpia
PIB_ts_trimestral_limpia <- tsclean(PIB_ts_trimestral)

# Outliers detectados
outliers_df <- tsoutliers(PIB_ts_trimestral) %>% as.data.frame()

# Convertir índice a tiempo (año.trimestre en este caso)
outliers_df$time <- time(PIB_ts_trimestral)[outliers_df$index]

# Gráfico
autoplot(PIB_ts_trimestral_limpia, series="clean", color='red', lwd=0.9) +
  autolayer(PIB_ts_trimestral, series="original", color='gray', lwd=1) +
  geom_point(data = outliers_df, aes(x=time, y=replacements), col='blue') +
  labs(x = "Tiempo", y = "PIB Canadá (trimestral)") +
  theme_minimal()

# --- MONEY SUPPLY:
tsoutliers(money_suppy_ts_trimestral) # detecta el outlier 
tsclean(money_suppy_ts_trimestral)-money_suppy_ts_trimestral # si da 0 es porque no lo ha remplazado, sino es que en el tsclean ha remplazado el valor

# Serie limpia
money_supply_ts_trimestral_limpia <- tsclean(money_suppy_ts_trimestral) # no hay outliers

# Outliers detectados
outliers_df <- tsoutliers(money_suppy_ts_trimestral) %>% as.data.frame()

# Convertir índice a tiempo (año.trimestre en este caso)
outliers_df$time <- time(money_suppy_ts_trimestral)[outliers_df$index]

# Gráfico
autoplot(money_supply_ts_trimestral_limpia, series="clean", color='red', lwd=0.9) +
  autolayer(money_suppy_ts_trimestral, series="original", color='gray', lwd=1) +
  geom_point(data = outliers_df, aes(x=time, y=replacements), col='blue') +
  labs(x = "Tiempo", y = "MONEY SUPPLY Canadá (trimestral)") +
  theme_minimal()

# --- STOCK MARKET: 
tsoutliers(stock_market_ts_trimestral) # detecta el outlier 
tsclean(stock_market_ts_trimestral)-stock_market_ts_trimestral # no hay ningun outlier

# Serie limpia
stock_market_ts_trimestral_limpia <- tsclean(stock_market_ts_trimestral) # no hay outliers

# Outliers detectados
outliers_df <- tsoutliers(stock_market_ts_trimestral_limpia) %>% as.data.frame()

# Convertir índice a tiempo (año.trimestre en este caso)
outliers_df$time <- time(stock_market_ts_trimestral)[outliers_df$index]

# Gráfico
autoplot(stock_market_ts_trimestral_limpia, series="clean", color='red', lwd=0.9) +
  autolayer(stock_market_ts_trimestral, series="original", color='gray', lwd=1) +
  geom_point(data = outliers_df, aes(x=time, y=replacements), col='blue') +
  labs(x = "Tiempo", y = "STOCK MARKET Canadá (trimestral)") +
  theme_minimal()

# -- UNEMPLOYMENT RATE: 
tsoutliers(unempoloyment_ts_trimestral)
tsclean(unempoloyment_ts_trimestral)-unempoloyment_ts_trimestral # si da 0 es porque no lo ha remplazado, sino es que en el tsclean ha remplazado el valor

# Serie limpia
unempoloyment_ts_trimestral_limpia <- tsclean(unempoloyment_ts_trimestral)

# Outliers detectados
outliers_df <- tsoutliers(unempoloyment_ts_trimestral) %>% as.data.frame()

# Convertir índice a tiempo (año.trimestre en este caso)
outliers_df$time <- time(unempoloyment_ts_trimestral)[outliers_df$index]

# Gráfico
autoplot(unempoloyment_ts_trimestral_limpia, series="clean", color='red', lwd=0.9) +
  autolayer(unempoloyment_ts_trimestral, series="original", color='gray', lwd=1) +
  geom_point(data = outliers_df, aes(x=time, y=replacements), col='blue') +
  labs(x = "Tiempo", y = "UNEMPLOYMENT RATE Canadá (trimestral)") +
  theme_minimal()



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


# --- APLICAMOS LOG Y DIFERENCIAMOS PARA QUITAR TENDENCIA, ESTACIONALIDAD Y VARIANZA
# ---------------------------------- PIB --> con log
# 1. serie sin estacionar
tsdisplay(PIB_ts_trimestral_limpia) # parece tener varianza porque las fluctuaciones van aumentando mientras que el tiempo avanza

# 2. varianza
tsdisplay(log(PIB_ts_trimestral_limpia)) # quitamos varianza

# 3. tendencia --> diferenciando 
tsdisplay(diff(log(PIB_ts_trimestral_limpia))) # parece tener estacionalidad

# 4. estacionalidad --> miramos los lag
gglagplot(diff(log(IPC_ts_trimestral_limpia),lag=10)) # un lag=3 
tsdisplay(decompose(IPC_ts_trimestral_limpia)$seasonal) # confirmamos lag = 3
tsdisplay(diff(log(IPC_ts_trimestral_limpia), lag = 3))
# probamos diferenciando de nuevo
tsdisplay(diff(diff(log(IPC_ts_trimestral_limpia), lag = 3))) 
#parece tener mayor correlacion --> nos vale diferenciando una sola vez

# 5. guardamos la serie estacionaria:
pib_ts_est <- diff(log(IPC_ts_trimestral_limpia), lag = 3) # lag = 4 porque parece que tiene estacionalidad --> DIFERENCIAMOS CON EL ULTIMO PICO 4 TIEMPOS MÁS ATRÁS

# 6. APLICAMOS TEST: 
test_estacionaria(pib_ts_est) 

# 7. modelo auto arima para comparar con box cox: 
modelo_PIB <- auto.arima(pib_ts_est) #AIC=-765.79   AICc=-764.61   BIC=-747.35
checkresiduals(modelo_PIB)  # p-value = 0.06968

# ----------------------------------- PIB --> con box.cox
# 1. varianza --> con box.cox
lamda <- BoxCox.lambda(PIB_ts_trimestral_limpia)
pib_boxcox <- BoxCox(PIB_ts_trimestral_limpia,lamda)
tsdisplay(PIB_ts_trimestral_limpia)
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
modelo_PIB_2 <- auto.arima(pib_ts_2) #AIC=-951.21   AICc=-950.97   BIC=-943.34
checkresiduals(modelo_PIB_2)  # p-value = 0.3654

# ---------- COMPARANDO LOS MODELOS SALE MEJOR CON BOX COX --> ELEGIMOS PIB_TS_2

# ---------------------------- IPC

# 1. SERIE NO ESTACIONARIA
tsdisplay(IPC_ts_trimestral_limpia) 

# 2. VARIANZA --> BOX COX
BoxCox.lambda(IPC_ts_trimestral_limpia) #  -0.9999242
tsdisplay(BoxCox(IPC_ts_trimestral_limpia,-0.9999242))

# 3. TENDENCIA --> DIF
tsdisplay(diff(BoxCox(IPC_ts_trimestral_limpia,-0.9999242)))

# 4. ESTACIONALIDAD --> LAG
tsdisplay(decompose(diff(BoxCox(IPC_ts_trimestral_limpia,-0.9999242)))$seasonal)
gglagplot(diff(BoxCox(IPC_ts_trimestral_limpia,-0.9999242),lag=10)) # lag = 4
tsdisplay(diff(BoxCox(IPC_ts_trimestral_limpia,-0.9999242),lag=4))
tsdisplay(diff(diff(BoxCox(IPC_ts_trimestral_limpia,-0.9999242),lag=4)))

# 5. GUARDAMOS Y APLICAMOS TEST
ipc_ts_estacionaria <- diff(diff(BoxCox(IPC_ts_trimestral_limpia,-0.9999242),lag=4))
test_estacionaria(ipc_ts_estacionaria)

# 6. MODELO AUTO ARIMA 
modelo_IPC_auto_arima <- auto.arima(ipc_ts_estacionaria) #AIC=-1720.89   AICc=-1720.47   BIC=-1710.43
checkresiduals(modelo_IPC_auto_arima) #p-value = 0.2193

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
lamda <- BoxCox.lambda(PIB_ts_trimestral_limpia)
PIB_boxcox <- BoxCox(PIB_ts_trimestral_limpia, lamda)

# --- 2. Diferencias ---
PIB_diff4 <- diff(PIB_boxcox, lag = 4)      # diferencia estacional
PIB_ts_est_2 <- diff(PIB_diff4, lag = 1)    # diferencia regular

# --- 3. Guardar valores necesarios para revertir ---
ultimo_valor_dif_pib <- tail(PIB_diff4, 1)     # último valor antes de diff regular
ultimos_4_valores_pib <- tail(PIB_boxcox, 4)   # últimos 4 antes de diff estacional

# --- 4. Separar train / test ---
PIB_train <- window(PIB_ts_est_2, start = c(1998,1), end = c(2021,2))
PIB_test  <- window(PIB_ts_est_2, start = c(2021,3), end = c(2022,2))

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
PIB_test_unidades_ori <- window(PIB_ts_trimestral_limpia, start = c(2021,3), end = c(2022,2))
accuracy_PIB_autoarima <- accuracy(pred_PIB_original, PIB_test_unidades_ori)

print(accuracy_PIB_autoarima)

# --- 9. Diagnóstico de residuos ---
checkresiduals(pred_PIB_auto)


##### PARA EL INFORME: 
# El modelo ARIMA(5,0,2) sin componente estacional, ajustado sobre la serie estacionaria obtenida mediante transformaciones Box-Cox y diferenciaciones, presenta un MAPE de aproximadamente 23 %.
# Esto indica un error promedio moderado en la predicción del PIB. Sin embargo, el valor de Theil’s U > 1 sugiere que el modelo no supera al pronóstico ingenuo, probablemente debido a la omisión del componente estacional y a la sensibilidad del modelo ante choques estructurales.
# La ligera autocorrelación residual (ACF1 ≈ 0.21) confirma que aún quedan patrones temporales no capturados.

# ------ 4. JUNTAMOS TRAIN/TEST Y GRAFICAMOS ----- #
ts_final_PIB_arima <- ts(c(PIB_ts_trimestral_limpia, pred_PIB_original), frequency = 4, start = start(PIB_ts_trimestral_limpia))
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
ts_final_PIB_manual <- ts(c(PIB_ts_trimestral_limpia, pred_PIB_manual), frequency = 4, start = start(PIB_ts_trimestral_limpia))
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
ts_final_PIB_sarima <- ts(c(PIB_test_unidades_ori, pred_PIB_sarima), frequency = 4, start = start(PIB_ts_trimestral_limpia))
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
ts_final_PIB_arimax <- ts(c(PIB_ts_trimestral_limpia, pred_PIB_arimax), frequency = 4, start = start(PIB_ts_trimestral_limpia))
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

