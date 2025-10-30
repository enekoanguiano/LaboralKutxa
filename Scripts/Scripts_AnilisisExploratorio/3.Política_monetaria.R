# 3. POLÍTICA MONETARIA

library(dplyr)
library(readr)
library(plotly)
library(ggplot2)
library(lubridate)

colores_laboral_kutxa <- c(
  "Verde" = "#84BD00",
  "Magenta" = "#9B2D20",
  "Morado" = "#5F1F5E"
)

reservas <- procesar_datos("Datos/DatosTransformados/3.IPC/Reservas_Internacionales(Excluyendooro).csv")
interes_largo <- procesar_datos("Datos/DatosTransformados/3.IPC/Interes_Largo_plazo.csv")
interes_corto <- procesar_datos("Datos/DatosTransformados/3.IPC/Interes_corto_plazo(1año).csv")
usd <- read_csv("Datos/DatosTransformados/3.IPC/Cambio_de_DolarCanadiense_a_DolarAmericano.csv")


posibles_fechas <- c("fecha", "date", "observation_date", "time", "period")
col_fecha_reservas <- names(reservas_raw)[tolower(names(reservas_raw)) %in% posibles_fechas]

reservas <- reservas_raw %>%
  mutate(Fecha = as.Date(!!sym(col_fecha_reservas[1]))) %>%
  arrange(Fecha)

reservas_trimestral <- reservas %>%
  mutate(Trimestre = floor_date(Fecha, "quarter")) %>%
  group_by(Trimestre) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

reservas_mensual <- reservas %>%
  filter(Fecha >= as.Date("2021-09-01")) %>%
  mutate(Mes = floor_date(Fecha, "month")) %>%
  group_by(Mes) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))



col_fecha_largo <- names(interes_largo_raw)[tolower(names(interes_largo_raw)) %in% posibles_fechas]

interes_largo <- interes_largo_raw %>%
  mutate(Fecha = as.Date(!!sym(col_fecha_largo[1]))) %>%
  arrange(Fecha)

interes_largo_trimestral <- interes_largo %>%
  mutate(Trimestre = floor_date(Fecha, "quarter")) %>%
  group_by(Trimestre) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

interes_largo_mensual <- interes_largo %>%
  filter(Fecha >= as.Date("2021-09-01")) %>%
  mutate(Mes = floor_date(Fecha, "month")) %>%
  group_by(Mes) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))



col_fecha_corto <- names(interes_corto_raw)[tolower(names(interes_corto_raw)) %in% posibles_fechas]

interes_corto <- interes_corto_raw %>%
  mutate(Fecha = as.Date(!!sym(col_fecha_corto[1]))) %>%
  arrange(Fecha)

interes_corto_trimestral <- interes_corto %>%
  mutate(Trimestre = floor_date(Fecha, "quarter")) %>%
  group_by(Trimestre) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))

interes_corto_mensual <- interes_corto %>%
  filter(Fecha >= as.Date("2021-09-01")) %>%
  mutate(Mes = floor_date(Fecha, "month")) %>%
  group_by(Mes) %>%
  summarise(across(where(is.numeric), mean, na.rm = TRUE))



usd_mensual <- usd %>%
  mutate(Fecha = as.Date(observation_date, format = "%Y-%m-%d"),
         Mes = floor_date(Fecha, "month")) %>%
  group_by(Mes) %>%
  summarise(Media_USD = mean(DEXCAUS, na.rm = TRUE))


graficar_ggplot <- function(df, fecha_col, titulo, tipo = "linea", unidad = "") {
  var_num <- names(df)[sapply(df, is.numeric)][1]
  
  p <- ggplot(df, aes_string(x = fecha_col, y = var_num)) +
    theme_minimal(base_size = 14) +
    theme(
      plot.title = element_text(margin = margin(t = 30, b = 10)), 
      plot.margin = margin(t = 30, r = 20, b = 20, l = 20)
    ) +
    labs(title = titulo, x = "Fecha", y = unidad)
  
  if (tipo == "linea") {
    p <- p + geom_line(color = colores_laboral_kutxa["Verde"], size = 1.2)
  } else if (tipo == "barras") {
    p <- p + geom_col(fill = colores_laboral_kutxa["Magenta"])
  } else if (tipo == "puntos") {
    p <- p + geom_point(color = colores_laboral_kutxa["Morado"], size = 3)
  } else if (tipo == "area") {
    p <- p + geom_area(fill = colores_laboral_kutxa["Verde"], alpha = 0.4, color = colores_laboral_kutxa["Magenta"])
  } else if (tipo == "burbujas") {
    p <- p + geom_point(aes(size = !!sym(var_num), color = !!sym(var_num)),
                        alpha = 0.7) +
      scale_color_gradient(low = colores_laboral_kutxa["Verde"],
                           high = colores_laboral_kutxa["Magenta"]) +
      guides(size = FALSE)
  }
  
  return(ggplotly(p))
}


plotly_reservas_mensual <- graficar_ggplot(
  reservas_mensual, "Mes",
  "Reservas Internacionales - Mensual (desde Sep 2021)",
  "burbujas", "Millones de dólares (USD)"
)

plotly_reservas_trimestral <- graficar_ggplot(
  reservas_trimestral, "Trimestre",
  "Reservas Internacionales - Trimestral (todos los años)",
  "barras", "Millones de dólares (USD)"
)

plotly_interes_largo_mensual <- graficar_ggplot(
  interes_largo_mensual, "Mes",
  "Interés a Largo Plazo - Mensual",
  "burbujas", "%"
)

plotly_interes_largo_trimestral <- graficar_ggplot(
  interes_largo_trimestral, "Trimestre",
  "Interés a Largo Plazo - Trimestral",
  "puntos", "%"
)

plotly_interes_corto_mensual <- graficar_ggplot(
  interes_corto_mensual, "Mes",
  "Interés a Corto Plazo (1 año) - Mensual",
  "burbujas", "%"
)

plotly_interes_corto_trimestral <- graficar_ggplot(
  interes_corto_trimestral, "Trimestre",
  "Interés a Corto Plazo (1 año) - Trimestral",
  "puntos", "%"
)

plotly_cambio_usd <- plot_ly(usd_mensual, x = ~Mes, y = ~Media_USD,
                             type = 'bar',
                             marker = list(color = colores_laboral_kutxa["Verde"])) %>%
  layout(title = list(text = "Cambio promedio mensual CAD → USD", y = 0.95),
         xaxis = list(title = "Mes"),
         yaxis = list(title = "$ USD"),
         margin = list(t = 80))

plotly_reservas_mensual
plotly_reservas_trimestral
plotly_interes_largo_mensual
plotly_interes_largo_trimestral
plotly_interes_corto_mensual
plotly_interes_corto_trimestral
plotly_cambio_usd