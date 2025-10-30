# 1. CARGAMOS LIBRERIAS: 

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

# STOCK MARKET
variables_exogenas_canada$`Stock market index`[
  variables_exogenas_canada$Year == 2022 & variables_exogenas_canada$Month == 9
] <- 134.69753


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


# GUARDAMOS LA VARIABLE GDP SIN NA 
columna_pib_ipc_completa <- na.omit(pib_ipc_canada)
saveRDS(columna_pib_ipc_completa, "Datos/DatosTransformados/columna_pib_ipc_completa.rds")



# 6. IGUALAMOS FRECUENCIAS PASANDO IPC A TRIMESTRAL CALCULANDO LA MEDIA
# juntamos la columna de year con month para poder calcular la media trimestral
pib_ipc_canada <- pib_ipc_canada %>%
  mutate(fecha = as.Date(paste(Year, Month, "01", sep = "-")))
summary(pib_ipc_canada)
str(pib_ipc_canada) # ahora ya esta en formato fecha

# # calculamos media

# IPC mensual
IPC_ts_mensual <- ts(pib_ipc_canada$Consumer.Price.Index..CPI., start = 1996, frequency = 12)

# Pasar a trimestral promediando
IPC_ts_trimestral <- aggregate(IPC_ts_mensual, nfrequency = 4, FUN = mean)
IPC_ts_trimestral <- na.omit(IPC_ts_trimestral)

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
  mutate(Trimestre = Month / 3)

# Encontrar año inicial y trimestre inicial
año_inicio <- min(money_supply_trimestral$Year)
trimestre_inicio <- min(money_supply_trimestral$Trimestre[money_supply_trimestral$Year == año_inicio])

# Crear la serie temporal con la fecha inicial correcta
money_supply_ts_trimestral <- ts(
  money_supply_trimestral$`Money supply billion currency units`,
  start = c(año_inicio, trimestre_inicio),
  frequency = 4
)

# Eliminar NA
money_supply_ts_trimestral <- na.omit(money_supply_ts_trimestral)



# unemployment rate --> media
unempoloyment_ts_mensual <- ts(variables_exogenas_canada$`Unemployment rate percent`, 
                               start = 1996,
                               frequency = 12)

# Pasar a trimestral promediando
unempoloyment_ts_trimestral <- aggregate(unempoloyment_ts_mensual, 
                                         nfrequency = 4,
                                         FUN = mean)


# stock market --> coger ultimo mes
stock_market_trimestral <- variables_exogenas_canada %>% 
  filter(Month %in% c(3,6,9,12)) %>% 
  mutate(Trimestre = Month/3)

# Crear la serie temporal con la fecha inicial correcta
stock_market_ts_trimestral <- ts(
  stock_market_trimestral$`Stock market index`,
  start = c(año_inicio, trimestre_inicio),
  frequency = 4
)

# Eliminar NA
stock_market_ts_trimestral <- na.omit(stock_market_ts_trimestral)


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
gf_analisis_ipc <- plot_ts_analysis(IPC_ts_trimestral, titulo="IPC Canadá", desde=c(2000,1))

# PIB
gf_analisis_pib <- plot_ts_analysis(PIB_ts_trimestral, titulo="PIB Canadá", desde=c(2000,1))

# Money Supply
gf_analisis_ms <- plot_ts_analysis(money_supply_ts_trimestral , titulo="Money Supply Canadá", desde=c(2000,1))

# Unemployment Rate
gf_analisis_un <- plot_ts_analysis(unempoloyment_ts_trimestral, titulo="Unemployment Rate Canadá", desde=c(2000,1))

# Stock Market
gf_analisis_stm <- plot_ts_analysis(stock_market_ts_trimestral, titulo="Stock Market Canadá", desde=c(2000,1))


# 9. MIRAMOS OUTLIERS Y LOS QUITAMOS SI HACE FALTA
# ----- IPC
tsoutliers(IPC_ts_trimestral) # detecta el outlier --> no hay

# Serie limpia
IPC_ts_trimestral_limpia <- tsclean(IPC_ts_trimestral) # no hay outliers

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
gf_pib_outlier <- autoplot(PIB_ts_trimestral_limpia, series="clean", color='#9B2D20', lwd=0.9) +
  autolayer(PIB_ts_trimestral, series="original", color='grey', lwd=1) +
  geom_point(data = outliers_df, aes(x=time, y=replacements), col='#5F1F5E') +
  labs(x = "Tiempo", y = "PIB Canadá (trimestral)") +
  theme_minimal() + labs(
    title = "Corrección de outliers PIB")

# --- MONEY SUPPLY:
tsoutliers(money_supply_ts_trimestral) # detecta el outlier 

# Serie limpia
money_supply_ts_trimestral_limpia <- tsclean(money_supply_ts_trimestral) # hay outliers

# --- STOCK MARKET: 
tsoutliers(stock_market_ts_trimestral) # detecta el outlier 
tsclean(stock_market_ts_trimestral)-stock_market_ts_trimestral # no hay ningun outlier

# Serie limpia
stock_market_ts_trimestral_limpia <- tsclean(stock_market_ts_trimestral) # no hay outliers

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
gf_unemployment_outlier <- autoplot(unempoloyment_ts_trimestral_limpia, series="clean", color='#9B2D20', lwd=0.9) +
  autolayer(unempoloyment_ts_trimestral, series="original", color='gray', lwd=1) +
  geom_point(data = outliers_df, aes(x=time, y=replacements), col='#5F1F5E') +
  labs(x = "Tiempo", y = "UNEMPLOYMENT RATE Canadá (trimestral)",
       title= "Corrección de outliers unemployment rate") +
  theme_minimal()

######################### GUARDAR LAS SERIES LIMPIAS ###########################
saveRDS(PIB_ts_trimestral_limpia, "DatosTransformados/PIB_ts_trimestral_limpia.rds")
saveRDS(IPC_ts_trimestral_limpia, "DatosTransformados/IPC_ts_trimestral_limpia.rds")
saveRDS(stock_market_ts_trimestral_limpia, "DatosTransformados/stock_market_ts_trimestral_limpia.rds")
saveRDS(unempoloyment_ts_trimestral_limpia, "DatosTransformados/unempoloyment_ts_trimestral_limpia.rds")
saveRDS(money_supply_ts_trimestral_limpia, "DatosTransformados/money_supply_ts_trimestral_limpia.rds")


############################# GUARDAR GRAFICOS #################################
ggsave("Graficos/graficos limpieza/gf_analisis_ipc.pdf",gf_analisis_ipc)
ggsave("Graficos/graficos limpieza/gf_analisis_pib.pdf",gf_analisis_pib)
ggsave("Graficos/graficos limpieza/gf_analisis_stm.pdf",gf_analisis_stm)
ggsave("Graficos/graficos limpieza/gf_analisis_un.pdf",gf_analisis_un)
ggsave("Graficos/graficos limpieza/gf_analisis_ms.pdf",gf_analisis_ms)

ggsave("Graficos/graficos limpieza/gf_pib_outlier.pdf", gf_pib_outlier)
ggsave("Graficos/graficos limpieza/gf_analisis_ms.pdf", gf_unemployment_outlier)

