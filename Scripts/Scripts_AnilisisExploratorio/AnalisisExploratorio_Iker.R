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

colores_laboral_kutxa <- c("Verde" = "#84BD00", "Magenta" = "#9B2D20", "Morado" = "#5F1F5E")

# ==============================================
# Deficit_fiscal
# ==============================================


Deficit_fiscal$observation_date <- as.Date(Deficit_fiscal$observation_date, format = "%Y-%m-%d")

fig1 <- plot_ly(
  data = Deficit_fiscal,
  x = ~observation_date,
  y = ~CANGGXCNLGDP,
  type = 'scatter',
  mode = 'lines+markers',
  line = list(color = colores_laboral_kutxa["Verde"], width = 3),
  marker = list(size = 8, color = colores_laboral_kutxa["Magenta"]),
  text = ~paste("Año:", format(observation_date, "%Y"),
                "<br>Déficit (% PIB):", round(CANGGXCNLGDP, 2))
)

fig1 <- fig1 %>%
  layout(
    title = "Déficit fiscal de Canadá (% del PIB)",
    xaxis = list(title = "Año"),
    yaxis = list(title = "Déficit (% del PIB)"),
    hovermode = "x unified",
    plot_bgcolor = colores_laboral_kutxa["Gris"]
  )
fig1

# ==============================================
# DeudaPublica_delPIB_
# ==============================================

DeudaPublica_delPIB_$observation_date <- as.Date(DeudaPublica_delPIB_$observation_date, format = "%Y-%m-%d")
fig2 <- plot_ly(
  data = DeudaPublica_delPIB_,
  x = ~observation_date,
  y = ~DEBTTLCAA188A,
  type = 'scatter',
  mode = 'lines+markers',
  line = list(color = colores_laboral_kutxa["Verde"], width = 3),
  marker = list(size = 8, color = colores_laboral_kutxa["Magenta"]),
  text = ~paste("Año:", format(observation_date, "%Y"),
                "<br>Deuda (% del PIB):", round(DEBTTLCAA188A, 2))
)

fig2 <- fig2 %>% layout(
  title = "Deuda pública de Canadá (% del PIB)",
  xaxis = list(title = "Año"),
  yaxis = list(title = "Deuda (% del PIB)"),
  hovermode = "x unified",
  plot_bgcolor = colores_laboral_kutxa["Gris"]
)
fig2

# ==============================================
# Gasto_publico%
# ==============================================

GastoPublico$Year  <- as.numeric(as.character(GastoPublico$Year))
GastoPublico$Month <- as.numeric(as.character(GastoPublico$Month))

Columna_pib_ipc_completa$Year  <- as.numeric(as.character(Columna_pib_ipc_completa$Year))
Columna_pib_ipc_completa$Month <- as.numeric(as.character(Columna_pib_ipc_completa$Month))

GastoPublico <- GastoPublico %>%
  mutate(trimestre = case_when(
    Month %in% c(1,2,3) ~ 1,
    Month %in% c(4,5,6) ~ 2,
    Month %in% c(7,8,9) ~ 3,
    Month %in% c(10,11,12) ~ 4
  ))

Columna_pib_ipc_completa <- Columna_pib_ipc_completa %>%
  mutate(trimestre = case_when(
    Month %in% c(1,2,3) ~ 1,
    Month %in% c(4,5,6) ~ 2,
    Month %in% c(7,8,9) ~ 3,
    Month %in% c(10,11,12) ~ 4
  ))

GastoPublico_filtrado <- GastoPublico %>%
  filter(Year >= min(Columna_pib_ipc_completa$Year, na.rm = TRUE))

df_combinado <- left_join(GastoPublico_filtrado, Columna_pib_ipc_completa,
                          by = c("Year", "trimestre"))

df_combinado <- df_combinado %>%
  mutate(gasto_publico_billions = NAEXKP03CAQ189S / 1e9)


#Si hacemos el gasto publico/PIB*100 nos da el porcentaje que nos indica que tan grande es el gasto publico en la economia 
df_combinado <- df_combinado %>%
  mutate(gasto_pct_pib = (gasto_publico_billions / GDP.billion.currency.units) * 100)

df_combinado$gasto_pct_pib

#Añadimos una columna fecha para que a la hora de graficar el grafico se vea bien
df_combinado <- df_combinado %>%
  mutate(fecha = as.Date(paste0(Year, "-", (trimestre-1)*3 + 1, "-01")))

fig3 <- plot_ly(df_combinado, 
               x = ~fecha, 
               y = ~gasto_pct_pib, 
               type = 'scatter', 
               mode = 'lines+markers',
               line = list(color = colores_laboral_kutxa["Verde"]),
               marker = list(size = 6, color = colores_laboral_kutxa["Magenta"])) %>%
  layout(title = "Evolución del Gasto Público como % del PIB",
         xaxis = list(title = "Año"),
         yaxis = list(title = "% del PIB"),
         plot_bgcolor = colores_laboral_kutxa["Gris"])

fig3











