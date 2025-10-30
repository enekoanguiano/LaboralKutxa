#8. ANÁLISIS SECTORIAL

library(tidyverse)

crear_grafico <- function(datos, variable_y, titulo, color_linea, color_puntos, color_titulo) {
  datos %>%
    mutate(year = format(as.Date(observation_date), "%Y")) %>%
    group_by(year) %>%
    summarise(media = mean(!!sym(variable_y), na.rm = TRUE)) %>%
    ggplot(aes(x = year, y = media, group = 1)) +
    geom_line(color = color_linea, size = 1.2) +
    geom_point(color = color_puntos, size = 3) +
    theme_minimal() +
    labs(
      title = titulo,
      x = "Año",
      y = "Millions of US$"
    ) +
    theme(
      plot.title = element_text(color = color_titulo, size = 16, face = "bold"),
      axis.text.x = element_text(angle = 45, hjust = 1)
    )
}

colores_laboral_kutxa <- c(
  "Verde" = "#84BD00",
  "Magenta" = "#9B2D20",
  "Morado" = "#5F1F5F"
)

credito <- read.csv("Datos/DatosTransformados/Bloque2.AnálisisSectorial/Credito.csv")
mercado_monetario <- read.csv("Datos/DatosTransformados/Bloque2.AnálisisSectorial/Amount.csv")

grafico_credito <- crear_grafico(
  datos = credito,
  variable_y = "QCAPAM770A",
  titulo = "Crédito a Sector Privado no Financiero",
  color_linea = colores_laboral_kutxa["Verde"],
  color_puntos = colores_laboral_kutxa["Magenta"],
  color_titulo = colores_laboral_kutxa["Morado"]
)

grafico_mercado_monetario <- crear_grafico(
  datos = mercado_monetario,
  variable_y = "DMMISTRIAOFCCA",
  titulo = "Instrumentos del Mercado Monetario",
  color_linea = colores_laboral_kutxa["Verde"],
  color_puntos = colores_laboral_kutxa["Magenta"],
  color_titulo = colores_laboral_kutxa["Morado"]
)

print(grafico_credito)
print(grafico_mercado_monetario)

#############################################################
#############################################################