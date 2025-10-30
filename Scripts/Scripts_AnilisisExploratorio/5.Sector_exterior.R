# 5. SECTOR EXTERIOR

library(dplyr)
library(lubridate)
library(readr)
library(plotly)

colores_laboral_kutxa <- c(
  "Verde" = "#84BD00",
  "Magenta" = "#9B2D20",
  "Morado" = "#5F1F5E"
)

exportaciones <- read.csv("Datos/DatosTransformados/5.SECTOR_EXTERIOR/Exportaciones(Hacer_en_%delPIB).csv")
importaciones <- read.csv("Datos/DatosTransformados/5.SECTOR_EXTERIOR/Importaciones(Hacer_en_%del_PIB).csv")
pib <- read.csv("Datos/DatosOriginales/pib_ipc_paises_punto2.csv")


pib <- pib %>%
  mutate(Fecha = as.Date(paste(Year, Month, "01", sep = "-"))) %>%
  filter(Country == "Canada") %>%
  filter(!is.na(`GDP billion currency units`)) %>%
  select(`GDP billion currency units`, Fecha) %>%
  mutate(
    Trimestre = quarter(Fecha),
    Fecha = paste0(year(Fecha), " Q", Trimestre)
  ) %>%
  select(Fecha, `GDP billion currency units`)

exportaciones <- exportaciones %>% 
  mutate(Fecha = as.Date(observation_date)) %>%
  mutate(`Exportaciones (billions)` = XTEXVA01CAM664S / 1e9) %>%
  select(Fecha, `Exportaciones (billions)`) %>%
  mutate(
    Trimestre = quarter(Fecha),
    Fecha = paste0(year(Fecha), " Q", Trimestre)
  ) %>%
  group_by(Fecha) %>%
  summarise(`Exportaciones (billions)` = mean(`Exportaciones (billions)`, na.rm = TRUE))

importaciones <- importaciones %>% 
  mutate(Fecha = as.Date(observation_date)) %>%
  mutate(`Importaciones (billions)` = XTIMVA01CAM664S / 1e9) %>%
  select(Fecha, `Importaciones (billions)`) %>%
  mutate(
    Trimestre = quarter(Fecha),
    Fecha = paste0(year(Fecha), " Q", Trimestre)
  ) %>%
  group_by(Fecha) %>%
  summarise(`Importaciones (billions)` = mean(`Importaciones (billions)`, na.rm = TRUE))

data_final <- exportaciones %>%
  left_join(importaciones, by = "Fecha") %>%
  left_join(pib, by = "Fecha") %>%
  mutate(
    `Exportaciones (% PIB)` = (`Exportaciones (billions)` / `GDP billion currency units`) * 100,
    `Importaciones (% PIB)` = (`Importaciones (billions)` / `GDP billion currency units`) * 100
  )

grafico_trimestral <- plot_ly(data_final, x = ~Fecha) %>%
  add_trace(
    y = ~`Exportaciones (% PIB)`,
    type = 'scatter',
    mode = 'lines+markers',
    name = 'Exportaciones',
    line = list(color = colores_laboral_kutxa["Verde"], width = 3),
    marker = list(size = 6, color = colores_laboral_kutxa["Verde"])
  ) %>%
  add_trace(
    y = ~`Importaciones (% PIB)`,
    type = 'scatter',
    mode = 'lines+markers',
    name = 'Importaciones',
    line = list(color = colores_laboral_kutxa["Magenta"], width = 3),
    marker = list(size = 6, color = colores_laboral_kutxa["Magenta"])
  ) %>%
  layout(
    title = list(
      text = '<b>Exportaciones e Importaciones como % del PIB</b>',
      font = list(size = 20),
      y = 0.95
    ),
    xaxis = list(title = 'Fecha'),
    yaxis = list(title = '% del PIB'),
    hovermode = 'x unified',
    legend = list(orientation = 'h', x = 0.3, y = -0.2),
    plot_bgcolor = "#f9f9f9",
    paper_bgcolor = "#f9f9f9",
    margin = list(t = 90)  
  )

grafico_trimestral

exportaciones_mes <- exportaciones %>%
  mutate(Fecha = as.Date(paste0(substr(Fecha, 1, 4), "-", (as.numeric(substr(Fecha, 7, 7)) - 1)*3 + 1, "-01"))) %>%
  filter(Fecha >= as.Date("2021-09-01") & Fecha <= as.Date("2022-09-30"))

importaciones_mes <- importaciones %>%
  mutate(Fecha = as.Date(paste0(substr(Fecha, 1, 4), "-", (as.numeric(substr(Fecha, 7, 7)) - 1)*3 + 1, "-01"))) %>%
  filter(Fecha >= as.Date("2021-09-01") & Fecha <= as.Date("2022-09-30"))

pib_mes <- pib %>%
  mutate(Fecha = as.Date(paste0(substr(Fecha, 1, 4), "-", (as.numeric(substr(Fecha, 7, 7)) - 1)*3 + 1, "-01"))) %>%
  filter(Fecha >= as.Date("2021-09-01") & Fecha <= as.Date("2022-09-30"))

data_mes <- exportaciones_mes %>%
  left_join(importaciones_mes, by = "Fecha") %>%
  left_join(pib_mes, by = "Fecha") %>%
  mutate(
    `Exportaciones (% PIB)` = (`Exportaciones (billions)` / `GDP billion currency units`) * 100,
    `Importaciones (% PIB)` = (`Importaciones (billions)` / `GDP billion currency units`) * 100
  )

grafico_mensual <- plot_ly(data_mes, x = ~Fecha) %>%
  add_trace(
    y = ~`Exportaciones (% PIB)`,
    type = 'scatter',
    mode = 'lines+markers',
    name = 'Exportaciones',
    line = list(color = colores_laboral_kutxa["Verde"], width = 4),
    marker = list(size = 8, color = colores_laboral_kutxa["Verde"])
  ) %>%
  add_trace(
    y = ~`Importaciones (% PIB)`,
    type = 'scatter',
    mode = 'lines+markers',
    name = 'Importaciones',
    line = list(color = colores_laboral_kutxa["Magenta"], width = 4),
    marker = list(size = 8, color = colores_laboral_kutxa["Magenta"])
  ) %>%
  layout(
    title = list(
      text = '<b>Exportaciones e Importaciones como % del PIB (2021–2022)</b>',
      font = list(size = 20),
      y = 0.95
    ),
    xaxis = list(title = 'Fecha'),
    yaxis = list(title = '% del PIB'),
    hovermode = 'x unified',
    legend = list(orientation = 'h', x = 0.3, y = -0.2),
    plot_bgcolor = "#f9f9f9",
    paper_bgcolor = "#f9f9f9",
    margin = list(t = 90)
  )

grafico_mensual

balanza_pagos <- read_csv("C:/Users/nenek/Downloads/Balanza de pagos.csv")

balanza_pagos <- balanza_pagos %>%
  mutate(observation_date = as.Date(observation_date),
         Year = year(observation_date)) %>%
  arrange(Year)

plot <- plot_ly(balanza_pagos, 
                x = ~Year, 
                y = ~CANBCAGDPBP6,
                type = 'scatter', 
                mode = 'lines+markers',
                line = list(color = colores_laboral_kutxa["Morado"], width = 3),
                marker = list(
                  color = colores_laboral_kutxa["Morado"], 
                  size = 8,
                  line = list(color = 'white', width = 1.5)
                ),
                hovertemplate = paste(
                  "<b>Año:</b> %{x}<br>",
                  "<b>Balanza de pagos (% PIB):</b> %{y:.2f}<extra></extra>"
                ),
                name = "Balanza de pagos") %>%
  layout(
    title = list(
      text = "<b>Evolución anual de la balanza de pagos (% del PIB)</b>",
      font = list(size = 20),
      y = 0.95
    ),
    xaxis = list(
      title = "Año",
      showgrid = FALSE,
      zeroline = FALSE,
      tickangle = -45
    ),
    yaxis = list(
      title = "% del PIB",
      showgrid = TRUE,
      gridcolor = 'rgba(200,200,200,0.3)'
    ),
    plot_bgcolor = 'rgba(250,250,255,1)',
    paper_bgcolor = 'rgba(250,250,255,1)',
    hoverlabel = list(bgcolor = "white", font = list(color = "black")),
    font = list(family = "Arial", size = 13),
    margin = list(t = 90)  
  )

plot

#####################################################################
#####################################################################
