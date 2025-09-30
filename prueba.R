# 1. CARGAMOS LIBRERIAS: 
library(lubridate)
library(dplyr)
library(ggplot2)
library(zoo)
library(stringr)
library(fpp2)
library(readxl)     
library(gridExtra) 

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

# 5. IGUALAMOS FRECUENCIAS PASANDO IPC A TRIMESTRAL CALCULANDO LA MEDIA
# juntamos la columna de year con month para poder calcular la media trimestral
pib_ipc_canada <- pib_ipc_canada %>%
  mutate(fecha = as.Date(paste(Year, Month, "01", sep = "-")))
summary(pib_ipc_canada)
str(pib_ipc_canada) # ahora ya esta en formato fecha

# # calculamos media
# ipc_canada_trimestral <- pib_ipc_canada %>%
#   select(fecha, Consumer.Price.Index..CPI.) %>%
#   filter(!is.na(Consumer.Price.Index..CPI.)) %>%
#   mutate(trimestre = as.yearqtr(fecha)) %>%
#   group_by(trimestre) %>%
#   summarise(IPC = mean(Consumer.Price.Index..CPI., na.rm = TRUE)) 
# 
# # JUNTAMOS CON LA COLUMNA DEL PIB
# pib_trimestral <- na.omit(pib_ipc_canada)

# CALCULAMOS HACIENDO LA SUMA EL IPC CON AGREGATE
# IPC mensual
IPC_ts_mensual <- ts(pib_ipc_canada$Consumer.Price.Index..CPI., start = 1996, frequency = 12)

# Pasar a trimestral promediando
IPC_ts_trimestral <- aggregate(IPC_ts_mensual, nfrequency = 4, FUN = sum)

# # separamos la columna de trimestre en año y trimestre con la libreria stringr
# ipc_canada_trimestral$year <- str_sub(ipc_canada_trimestral$trimestre, 1, 4)
# ipc_canada_trimestral$trimestre <- str_sub(ipc_canada_trimestral$trimestre, 6, 7)

# serie temporal PIB
pib_trimestral <- na.omit(pib_ipc_canada$GDP.billion.currency.units)

PIB_ts_trimestral <- ts(pib_trimestral, start = c(1996, 1), frequency = 4)


# 6. PASAMOS A TRIMESTRAL LAS VARIABLES EXOGENAS CON DPLYR
# -- PASAMOS LA COLUMNA FECHA
variables_exogenas_canada <- variables_exogenas_canada %>%
  mutate(fecha = as.Date(paste(Year, Month, "01", sep = "-")))

# # 1. Para money supply, supongamos que queremos el promedio trimestral
# money_supply_trimestral <- variables_exogenas_canada %>%
#   select(fecha, `Money supply billion currency units`) %>%
#   filter(!is.na(`Money supply billion currency units`)) %>%
#   mutate(trimestre = as.yearqtr(fecha)) %>%
#   group_by(trimestre) %>%
#   summarise(Money_supply = mean(`Money supply billion currency units`, na.rm = TRUE)) 


# 
# # 2. Para unemployment rate, también promedio trimestral
# unemployment_rate_trimestral <- variables_exogenas_canada %>%
#   select(fecha, `Unemployment rate percent`) %>%
#   filter(!is.na(`Unemployment rate percent`)) %>%
#   mutate(trimestre = as.yearqtr(fecha)) %>%
#   group_by(trimestre) %>%
#   summarise(unemployment_rate = mean(`Unemployment rate percent`, na.rm = TRUE)) 
# 
# # 3. Para stock market index, tal vez te interese el valor de fin de trimestre
# stock_market_trimestral <- variables_exogenas_canada %>%
#   select(fecha, `Stock market index`) %>%
#   filter(!is.na(`Stock market index`)) %>%
#   mutate(trimestre = as.yearqtr(fecha)) %>%
#   group_by(trimestre) %>%
#   summarise(stock_market = mean(`Stock market index`, na.rm = TRUE)) 

# # 7. CREAMOS SERIE TEMPORAL PARA CADA VARIABLE
# # PIB E IPC
# serie_temporal_pib <- ts(pib_trimestral$GDP.billion.currency.units,start = 1996, frequency = 4)
# serie_temporal_ipc <- ts(ipc_canada_trimestral$IPC,start = 1996, frequency = 4)

# ---- VARIABLES EXOGENAS:  
# money supply mensual
money_suppy_ts_mensual <- ts(variables_exogenas_canada$`Money supply billion currency units`, start = 1996, frequency = 12)

# Pasar a trimestral promediando
money_suppy_ts_trimestral <- aggregate(money_suppy_ts_mensual, nfrequency = 4, FUN = sum)


# unemployment rate --> media
unempoloyment_ts_mensual <- ts(variables_exogenas_canada$`Unemployment rate percent`, start = 1996, frequency = 12)

# Pasar a trimestral promediando
unempoloyment_ts_trimestral <- aggregate(unempoloyment_ts_mensual, nfrequency = 4, FUN = mean)


# stock market --> suma
stock_market_ts_mensual <- ts(variables_exogenas_canada$`Stock market index`, start = 1996, frequency = 12)

# Pasar a trimestral promediando
stock_market_ts_trimestral <- aggregate(stock_market_ts_mensual, nfrequency = 4, FUN = sum)



# serie_temporal_money_supply <- ts(money_supply_trimestral$Money_supply, start = 1996, frequency = 4)
# serie_temporal_unemployment <- ts(unemployment_rate_trimestral$unemployment_rate, start = 1996, frequency = 4)
# serie_temporal_stock_market <- ts(stock_market_trimestral$stock_market, start = 1996, frequency = 4)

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
IPC_ts_trimestral_limpia <- tsclean(IPC_ts_trimestral)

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
money_supply_ts_trimestral_limpia <- tsclean(money_suppy_ts_trimestral)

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




# 9. PREDICCIONES CON ARIMA TENIENDO TODAS LAS VARIABLES EN UN DF
# Preparar dataset unificado
panel_canada <- data.frame(
  IPC = as.numeric(IPC_ts_trimestral),
  PIB = as.numeric(PIB_ts_trimestral),
  Money = as.numeric(money_suppy_ts_trimestral),
  Unemployment = as.numeric(unempoloyment_ts_trimestral),
  Stock = as.numeric(stock_market_ts_trimestral)
)

# quitar filas con NA (por huecos en algunas series)
panel_canada <- na.omit(panel_canada)

# alinear longitud de series
n <- nrow(panel_canada)
serie_ipc <- ts(panel_canada$IPC, start=c(1996,1), frequency=4)
xreg_vars <- as.matrix(panel_canada[,c("PIB","Money","Unemployment","Stock")])

# =========================
# 3. Modelado ARIMAX
# =========================
fit <- auto.arima(serie_ipc, xreg=xreg_vars, seasonal=TRUE, stepwise=FALSE, approximation=FALSE)
summary(fit)

# =========================
# 4. Forecast último trimestre 2022
# =========================
# necesitas valores exógenos para 2022Q4
# (si los tienes en tu excel, los pasas aquí. Si no, pon NA o una proyección sencilla)
xreg_future <- matrix(c(PIB_2022Q4,
                        Money_2022Q4,
                        Unemployment_2022Q4,
                        Stock_2022Q4),
                      nrow=1)

forecast_ipc <- forecast(fit, xreg=xreg_future, h=1)
autoplot(forecast_ipc) +
  ggtitle("Predicción IPC Canadá - 2022Q4") +
  theme_minimal()

forecast_ipc
