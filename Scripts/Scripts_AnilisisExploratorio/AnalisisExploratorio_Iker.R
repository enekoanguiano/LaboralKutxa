library(openxlsx)
library(plotly)
library(lubridate)
library(dplyr)


getwd()
Deficit_fiscal <- read.csv("Datos/DatosTransformados/4.POLITICAFISCAL(GASTOYDEUDA)/Déficitfiscal.csv")
DeudaPublica_delPIB_ <- read.csv("Datos/DatosTransformados/4.POLITICAFISCAL(GASTOYDEUDA)/DeudaPublica(%delPIB).csv")
GastoPublico <- read.csv("Datos/DatosTransformados/4.POLITICAFISCAL(GASTOYDEUDA)/GastoPublico.csv")
Columna_pib_ipc_completa <- readRDS("Datos/DatosTransformados/4.POLITICAFISCAL(GASTOYDEUDA)/columna_pib_ipc_completa.rds")

GastoPublico$observation_date <- as.Date(GastoPublico$observation_date)
GastoPublico$Year <- year(GastoPublico$observation_date)
GastoPublico$Month <- month(GastoPublico$observation_date)



# ==============================================
# Deficit_fiscal
# ==============================================

colnames(Deficit_fiscal) <- c("observation_date", "CANGGXCNLGDP")

Deficit_fiscal$observation_date <- as.Date(Deficit_fiscal$observation_date, format = "%Y-%m-%d")

fig <- plot_ly(
  data = Deficit_fiscal,
  x = ~observation_date,
  y = ~CANGGXCNLGDP,
  type = 'scatter',
  mode = 'lines+markers',
  line = list(color = 'blue', width = 3),
  marker = list(size = 8, color = 'red'),
  text = ~paste("Año:", format(observation_date, "%Y"),
                "<br>Déficit (% PIB):", round(CANGGXCNLGDP, 2))
)

fig <- fig %>%
  layout(
    title = "Déficit fiscal de Canadá (% del PIB)",
    xaxis = list(title = "Año"),
    yaxis = list(title = "Déficit (% del PIB)"),
    hovermode = "x unified"
  )
fig



# ==============================================
# DeudaPublica_delPIB_
# ==============================================

colnames(DeudaPublica_delPIB_) <- c("observation_date", "DEBTTLCAA188A")
DeudaPublica_delPIB_$observation_date <- as.Date(DeudaPublica_delPIB_$observation_date, format = "%Y-%m-%d")
fig <- plot_ly(
  data = DeudaPublica_delPIB_,
  x = ~observation_date,
  y = ~DEBTTLCAA188A,
  type = 'scatter',
  mode = 'lines+markers',
  line = list(color = 'green', width = 3),
  marker = list(size = 8, color = 'darkgreen'),
  text = ~paste("Año:", format(observation_date, "%Y"),
                "<br>Deuda (% del PIB):", round(DEBTTLCAA188A, 2))
)

fig <- fig %>% layout(
  title = "Deuda pública de Canadá (% del PIB)",
  xaxis = list(title = "Año"),
  yaxis = list(title = "Deuda (% del PIB)"),
  hovermode = "x unified"
)

fig



# ==============================================
# Gasto_publico%  #Tengo que conseguir la columna de pib_ipc en trimestral
# ==============================================
# Asegurarse de que año y mes sean numéricos
GastoPublico$Year  <- as.numeric(as.character(GastoPublico$Year))
GastoPublico$Month <- as.numeric(as.character(GastoPublico$Month))

Columna_pib_ipc_completa$Year  <- as.numeric(as.character(Columna_pib_ipc_completa$Year))
Columna_pib_ipc_completa$Month <- as.numeric(as.character(Columna_pib_ipc_completa$Month))

# GastoPublico_filtrado <- GastoPublico %>%
#   filter(Year >= 1996)



# df_combinado <- left_join(GastoPublico_filtrado, Columna_pib_ipc_completa, by = c("Year", "Month"))
# 
# df_combinado <- df_combinado %>%
#   mutate(gasto_publico_billions = gasto_publico / 1e9)
# 
# df_combinado <- df_combinado %>%
#   mutate(gasto_pct_pib = (gasto_publico_billions / pib) * 100)
# 
# head(df_combinado[, c("year", "month", "gasto_publico", "gasto_publico_billions", "pib", "gasto_pct_pib")])











