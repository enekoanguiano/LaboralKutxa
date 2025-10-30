#6. MERCADO DE TRABAJO

library(dplyr)
library(plotly)
library(webshot)

colores_laboral_kutxa <- c(
  "Verde" = "#84BD00",
  "Magenta" = "#9B2D20",
  "Morado" = "#5F1F5E"
)

salario_medio <- read.csv("Datos/DatosTransformados/6.MERCADO_DE_TRABAJO/Salariomedio(porhora).txt")
ipc <- read.csv("Datos/DatosTransformados/2.IPC/IPC(%).csv")

salario_medio <- salario_medio[1:26, ] %>%
  group_by(Type.of.work) %>%
  arrange(REF_DATE) %>%
  mutate(cambio_pct = (VALUE / lag(VALUE) - 1) * 100) %>%
  ungroup() %>%
  mutate(Year = as.numeric(substr(REF_DATE, 1, 4))) %>%
  group_by(Year) %>%
  summarise(cambio_salario = mean(cambio_pct, na.rm = TRUE))

ipc$observation_date <- as.Date(ipc$observation_date)
ipc <- ipc %>%
  mutate(Year = format(observation_date, "%Y")) %>%
  select(Year, FPCPITOTLZGCAN)

data_plot <- merge(ipc, salario_medio, by = "Year", all = TRUE)

fig <- plot_ly(data = data_plot) %>%
  add_lines(
    x = ~Year,
    y = ~FPCPITOTLZGCAN,
    name = "Inflación (IPC)",
    line = list(color = colores_laboral_kutxa["Magenta"], width = 3)
  ) %>%
  add_lines(
    x = ~Year,
    y = ~cambio_salario,
    name = "Cambio Salario Medio",
    line = list(color = colores_laboral_kutxa["Verde"], width = 3)
  ) %>%
  layout(
    title = list(
      text = "Inflación y cambio de Salario Medio interanuales (%)",
      y = 0.95
    ),
    xaxis = list(title = "Año"),
    yaxis = list(title = "(%)"),
    hovermode = "x unified",
    legend = list(x = 0.4, y = 0.9),
    margin = list(t = 100)
  )

fig

##############################################################
##############################################################