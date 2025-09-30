library(lubridate)
library(dplyr)
library(ggplot2)
library(zoo)
library(stringr)
library(fpp2)
library(readxl)

# DESCARGAMOS LOS DATOS
setwd(".\\Datos")
pib_ipc_paises <- read.csv("pib_ipc_paises_punto2.csv")
variables_exogenas <- read_excel("exogenas_paises_punto2.xlsx")

# ANALISIS DE LOS DATOS
str(pib_ipc_paises)
summary(pib_ipc_paises)
pib_ipc_paises$Country <- as.factor(pib_ipc_paises$Country)

# no vamos a cambiar las columnas de año y mes a date porque no nos sirve

str(variables_exogenas)
variables_exogenas$Country <- as.factor(variables_exogenas$Country)
summary(variables_exogenas)  # pasamos a numerico las variables
variables_exogenas$`Money supply billion currency units` <- as.numeric(variables_exogenas$`Money supply billion currency units`)
variables_exogenas$`Unemployment rate percent` <- as.numeric(variables_exogenas$`Unemployment rate percent`)
variables_exogenas$`Stock market index` <- as.numeric(variables_exogenas$`Stock market index`)

# -------- FILTRAR SOLO POR CANADA
# FICHERO PIB IPC
pib_ipc_canada <- pib_ipc_paises %>% filter(Country == "Canada")
# quitamos la columna de continent
pib_ipc_canada <- pib_ipc_canada[,-c(2,3)]

# vemos que los datos de GDP nos las dan trimestralmente mientras que el CPI nos la
# da mensualmente, por lo que tenemos celdas con NA en los meses que no tenemos el dato
# de GDP

# podemos o calcular el CPI trimestralmente o coger el último mes como referencia, 
# o trabajar las dos con distintas frecuencias


# FICHERO VARIABLES EXOGENAS
variables_exogenas_canada <- variables_exogenas %>% 
  filter(Country == "Canada")
summary(variables_exogenas_canada)

# vemos como las ultimas instancias son celdas vacias (las predicciones que tenemos que realizar)
# y mientras que no tenemos ninguna instancia del año 2022 en la variable de Stock 
# Market Index, las variables money supply y unemployment rate cuentan con instancias
# hasta el último trimestre


# COMO LO QUE NOS INTERESA ES LA PREDICCION TRIMESTRALMENTE, VAMOS A PASAR LA COLUMNA
# DEL IPC A TRIMESTRAL: 
# juntamos la columna de year con month para poder calcular la media trimestral
pib_ipc_canada <- pib_ipc_canada %>%
  mutate(fecha = as.Date(paste(Year, Month, "01", sep = "-")))
summary(pib_ipc_canada)
str(pib_ipc_canada) # ahora ya esta en formato fecha

# calculamos media
ipc_canada_trimestral <- pib_ipc_canada %>%
  select(fecha, Consumer.Price.Index..CPI.) %>%
  filter(!is.na(Consumer.Price.Index..CPI.)) %>%
  mutate(trimestre = as.yearqtr(fecha)) %>%
  group_by(trimestre) %>%
  summarise(IPC = mean(Consumer.Price.Index..CPI., na.rm = TRUE)) 

# JUNTAMOS CON LA COLUMNA DEL PIB
pib_trimestral <- na.omit(pib_ipc_canada)

# separamos la columna de trimestre en año y trimestre con la libreria stringr

ipc_canada_trimestral$year <- str_sub(ipc_canada_trimestral$trimestre, 1, 4)
ipc_canada_trimestral$trimestre <- str_sub(ipc_canada_trimestral$trimestre, 6, 7)

# ---------------------- PASAR A TRIMESTRAL LAS VARIABLES EXOGENAS 
# por ahora no tenemos las formulas para pasarlo a trimestal pero calculamos la media 
# y luego en aggregate ponemos la funcion necesaria

# -- PASAMOS LA COLUMNA FECHA
variables_exogenas_canada <- variables_exogenas_canada %>%
  mutate(fecha = as.Date(paste(Year, Month, "01", sep = "-")))

# 1. Para money supply, supongamos que queremos el promedio trimestral
money_supply_trimestral <- variables_exogenas_canada %>%
  select(fecha, `Money supply billion currency units`) %>%
  filter(!is.na(`Money supply billion currency units`)) %>%
  mutate(trimestre = as.yearqtr(fecha)) %>%
  group_by(trimestre) %>%
  summarise(Money_supply = mean(`Money supply billion currency units`, na.rm = TRUE)) 

# ----------------------------- DE OTRA FORMA !!!!!!!!!!!!!!!!!!! 
ms <- zoo(
  variables_exogenas_canada$`Money supply billion currency units`,
  order.by = as.Date(variables_exogenas_canada$fecha)
)
money_supply_trimestralmente <- aggregate(ms, 
                            as.yearqtr, 
                            mean)

# 2. Para unemployment rate, también promedio trimestral
unemployment_rate_trimestral <- variables_exogenas_canada %>%
  select(fecha, `Unemployment rate percent`) %>%
  filter(!is.na(`Unemployment rate percent`)) %>%
  mutate(trimestre = as.yearqtr(fecha)) %>%
  group_by(trimestre) %>%
  summarise(unemployment_rate = mean(`Unemployment rate percent`, na.rm = TRUE)) 

# 3. Para stock market index, tal vez te interese el valor de fin de trimestre
stock_market_trimestral <- variables_exogenas_canada %>%
  select(fecha, `Stock market index`) %>%
  filter(!is.na(`Stock market index`)) %>%
  mutate(trimestre = as.yearqtr(fecha)) %>%
  group_by(trimestre) %>%
  summarise(stock_market = mean(`Stock market index`, na.rm = TRUE)) 


# --- PASARLO A SERIE TEMPORAL: una serie temporal para cada variable
# PIB E IPC
serie_temporal_pib <- ts(pib_trimestral$GDP.billion.currency.units,start = 1996, end = 2022, frequency = 4)
serie_temporal_ipc <- ts(ipc_canada_trimestral$IPC,start = 1996, end = 2022, frequency = 4)

# ---- VARIABLES EXOGENAS:  
serie_temporal_money_supply <- ts(money_supply_trimestral$Money_supply, start = 1996, end = 2022, frequency = 4)
serie_temporal_unemployment <- ts(unemployment_rate_trimestral$unemployment_rate, start = 1996, end = 2022, frequency = 4)
serie_temporal_stock_market <- ts(stock_market_trimestral$stock_market, start = 1996, end = 2022, frequency = 4)


# --------------------------- ANÁLISIS EXPLORATORIO DE LAS VARIABLES
# Graficamos las series temporales para ver estacionariedad etc
# ----- PIB
autoplot(serie_temporal_pib, colour = "darkblue", size = 1.2) +
  ggtitle("Serie temporal de PIB trimestralmente") +
  xlab("Tiempo") + ylab("Valores") +
  theme_minimal()  

ggseasonplot(serie_temporal_pib, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de PIB CANADA") +
  ylab("Valores") +
  theme_minimal() # para que se vea más claro, voy a coger la evolucion solo desde
# el año 2000
seire_2002_pib <- window(serie_temporal_pib, start = c(2002, 1))
ggseasonplot(seire_2002_pib, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de PIB CANADA") +
  ylab("Valores") +
  theme_minimal()

# --- IPC
autoplot(serie_temporal_ipc, colour = "darkblue", size = 1.2) +
  ggtitle("Serie temporal de IPC trimestralmente") +
  xlab("Tiempo") + ylab("Valores") +
  theme_minimal()  


ggseasonplot(serie_temporal_ipc, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de IPC CANADA") +
  ylab("Valores") +
  theme_minimal() # para que se vea más claro, voy a coger la evolucion solo desde
# el año 2000
seire_2002_ipc <- window(serie_temporal_ipc, start = c(2002, 1))
ggseasonplot(seire_2002_ipc, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de IPC CANADA") +
  ylab("Valores") +
  theme_minimal()

# --- MONEY SUPPLY
autoplot(serie_temporal_money_supply)
autoplot(serie_temporal_money_supply, colour = "darkblue", size = 1.2) +
  ggtitle("Serie temporal de MONEY SUPPLY mensualmente") +
  xlab("Tiempo") + ylab("Valores") +
  theme_minimal()  # claramente tiene una tendencia


ggseasonplot(serie_temporal_money_supply, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de MONEY SUPPLY") +
  ylab("Valores") +
  theme_minimal() # para que se vea más claro, voy a coger la evolucion solo desde
# el año 2002
seire_2002_money_supply <- window(serie_temporal_money_supply, start = c(2002, 1))
ggseasonplot(seire_2002_money_supply, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de MONEY SUPPLY") +
  ylab("Valores") +
  theme_minimal()

# --- UNEMPLOYMENT RATE
autoplot(serie_temporal_unemployment, colour = "darkblue", size = 1.2) +
  ggtitle("Serie temporal de UNEMPLOYMENT RATE mensualmente") +
  xlab("Tiempo") + ylab("Valores") +
  theme_minimal()  # MUCHÍSIMO CAMBIO, PICO EN 2021 (PUEDE SER OUTLIER)


ggseasonplot(serie_temporal_unemployment, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de UNEMPLOYMENT RATE") +
  ylab("Valores") +
  theme_minimal() 

# --- STOCK MARKET
autoplot(serie_temporal_stock_market, colour = "darkblue", size = 1.2) +
  ggtitle("Serie temporal de STOCK MARKET mensualmente") +
  xlab("Tiempo") + ylab("Valores") +
  theme_minimal()  # parte de tendencia pero no del todo clara, también hay muchos cambios y posible outlier de 2008


ggseasonplot(serie_temporal_stock_market, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de STOCK MARKET") +
  ylab("Valores") +
  theme_minimal() # para que se vea más claro, voy a coger la evolucion solo desde
# el año 2002
seire_2002_stock_market <- window(serie_temporal_stock_market, start = c(2002, 1))
ggseasonplot(seire_2002_stock_market, year.labels = TRUE, year.labels.left = F) +
  ggtitle("Gráfico estacional de STOCK MARKET") +
  ylab("Valores") +
  theme_minimal()


# ------------------------ DETECTANDO OUTLIERS
tsoutliers(serie_temporal_money_supply)
tsoutliers(serie_temporal_ipc)
serie_temporal_money_supply[284]
