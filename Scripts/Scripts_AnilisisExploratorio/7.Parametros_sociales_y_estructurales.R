#7. PARAMETROS SOCIALES Y ESTRUCTURALES
#Cargar librerias
library(dplyr)
library(lubridate)
library(plotly)

#Cargar datos

Indice_de_Gini<-read.csv("Datos/DatosTransformados/7.PARAMETROS_SOCIALES_Y_ESTRUCTURALES/Indice_Gini(hasta 2020).csv")
Publicaciones_en_Indeed_de_puestos_de_trabajo<-read.csv("Datos/DatosTransformados/7.PARAMETROS_SOCIALES_Y_ESTRUCTURALES/Publicaciones_en_Indeed_de_puestos_de_trabajo_en_I+D.csv")



head(Publicaciones_en_Indeed_de_puestos_de_trabajo)

# Asegurarnos de que observation_date sea tipo Date
Publicaciones_en_Indeed_de_puestos_de_trabajo <- Publicaciones_en_Indeed_de_puestos_de_trabajo %>%
  mutate(observation_date = as.Date(observation_date),
         year = year(observation_date),
         month = month(observation_date))  

# Agrupar por año y mes y sumar los días
Publicaciones_mensual <- Publicaciones_en_Indeed_de_puestos_de_trabajo %>%
  group_by(year, month) %>%
  summarise(IHLIDXCATPSCREDE_mensual = sum(IHLIDXCATPSCREDE, na.rm = TRUE)) %>%
  ungroup() %>%
  mutate(fecha = as.Date(paste(year, month, "01", sep = "-")))

# PALETA LABORAL KUTXA
colores_laboral_kutxa <- c(
  "Verde" = "#84BD00", 
  "Magenta" = "#9B2D20", 
  "Morado" = "#5F1F5E"
)

# PREPARAR DATOS
gini_data <- Indice_de_Gini %>%
  mutate(observation_date = as.Date(observation_date),
         Year = as.numeric(format(observation_date, "%Y"))) 

# GRÁFICO 1: LÍNEA INTERACTIVA (Índice de Gini)
plot_gini <- plot_ly(
  gini_data,
  x = ~observation_date,
  y = ~SIPOVGINICAN,
  type = 'scatter',
  mode = 'lines+markers',
  line = list(color = colores_laboral_kutxa["Verde"], width = 3),
  marker = list(size = 6, color = colores_laboral_kutxa["Magenta"]),
  hovertemplate = 'Fecha: %{x|%Y}<br>Gini: %{y:.1f}<extra></extra>'
) %>%
  layout(
    title = list(text = '<b>Índice de Gini de Canadá (1992-2020)</b>', x = 0.5),
    margin = list(t = 80),  
    xaxis = list(title = 'Fecha', rangeslider = list(visible = TRUE), type = 'date'),
    yaxis = list(
      title = 'Coeficiente de Gini',
      range = c(20, max(gini_data$SIPOVGINICAN) + 1),
      tick0 = 20,
      dtick = 5
    ),
    paper_bgcolor = '#f0f0f0',
    plot_bgcolor = '#ffffff',
    hovermode = 'x unified',
    showlegend = FALSE
  )

plot_gini

# GRÁFICO 2: BARRAS ANUAL
plot_barras <- plot_ly(
  gini_data,
  x = ~Year,
  y = ~SIPOVGINICAN,
  type = 'bar',
  marker = list(
    color = ~SIPOVGINICAN,
    colorscale = list(
      c(0, colores_laboral_kutxa["Magenta"]),
      c(0.5, colores_laboral_kutxa["Morado"]),
      c(1, colores_laboral_kutxa["Verde"])
    ),
    showscale = TRUE,
    colorbar = list(title = 'Gini')
  ),
  hovertemplate = 'Año: %{x}<br>Gini: %{y:.1f}<extra></extra>'
) %>%
  layout(
    title = list(text = '<b>Evolución Anual del Índice de Gini</b>', x = 0.5),
    margin = list(t = 80),  
    xaxis = list(title = 'Año', tickmode = 'linear', dtick = 2),
    yaxis = list(
      title = 'Coeficiente de Gini',
      range = c(20, max(gini_data$SIPOVGINICAN) + 1),
      tick0 = 20,
      dtick = 5
    ),
    paper_bgcolor = '#f0f0f0',
    plot_bgcolor = '#ffffff',
    showlegend = FALSE
  )

plot_barras

# GRÁFICO 3: PUBLICACIONES MENSUALES
plot_publicaciones <- plot_ly(
  Publicaciones_mensual,
  x = ~fecha,
  y = ~IHLIDXCATPSCREDE_mensual,
  type = 'scatter',
  mode = 'lines+markers',
  line = list(color = colores_laboral_kutxa["Morado"], width = 3),
  marker = list(size = 6, color = colores_laboral_kutxa["Verde"]),
  hovertemplate = 'Fecha: %{x|%b %Y}<br>Publicaciones: %{y:.0f}<extra></extra>'
) %>%
  layout(
    title = list(text = '<b>Publicaciones Mensuales (2020-2022)</b>', x = 0.5),
    margin = list(t = 80),  
    xaxis = list(
      title = 'Fecha',
      rangeslider = list(visible = TRUE),
      type = 'date',
      tickformat = "%b %Y"
    ),
    yaxis = list(title = 'Número de Publicaciones'),
    paper_bgcolor = '#f0f0f0',
    plot_bgcolor = '#ffffff',
    hovermode = 'x unified',
    showlegend = FALSE
  )

plot_publicaciones


# Grafico población Canadá
Datos<- read.csv("C:\\Users\\inigo\\Downloads\\1710000501_databaseLoadingData.csv")
colnames(Datos)
library(dplyr)
library(plotly)

Datos <- Datos[-(1:21), ]

Datos <- Datos %>%
  filter(REF_DATE == 2002 | REF_DATE == 2022) %>%
  select(REF_DATE, Age.group, VALUE)

Datos_2022<- Datos %>%
  filter(REF_DATE == 2022)

Datos_2002<- Datos %>%
  filter(REF_DATE == 2002)

colores_laboral_kutxa <- c(
  "Verde" = "#84BD00",
  "Magenta" = "#9B2D20",
  "Morado" = "#5F1F5E"
)

# Separar la edad media y los datos de grupos etarios
edad_media_2002 <- as.numeric(Datos_2002$VALUE[Datos_2002$Age.group == "Median age"])
edad_media_2022 <- as.numeric(Datos_2022$VALUE[Datos_2022$Age.group == "Median age"])

Datos_2002_plot <- Datos_2002 %>% filter(Age.group != "Median age") %>%
  mutate(VALUE = -as.numeric(VALUE)) 

Datos_2022_plot <- Datos_2022 %>% filter(Age.group != "Median age") %>%
  mutate(VALUE = as.numeric(VALUE))

# Función para encontrar el grupo de edad correspondiente a una edad media
encontrar_grupo_edad <- function(edad_media, grupos_edad) {
  limites_inferiores <- sapply(grupos_edad, function(grupo) {
    as.numeric(strsplit(grupo, " to ")[[1]][1])
  })
  
  for (i in 1:length(limites_inferiores)) {
    if (i < length(limites_inferiores)) {
      if (edad_media >= limites_inferiores[i] && edad_media < limites_inferiores[i+1]) {
        return(grupos_edad[i])
      }
    } else {
      if (edad_media >= limites_inferiores[i]) {
        return(grupos_edad[i])
      }
    }
  }
  return(grupos_edad[1]) 
}

# Encontrar los grupos de edad para las edades medias
grupo_edad_2002 <- encontrar_grupo_edad(edad_media_2002, unique(Datos_2002_plot$Age.group))
grupo_edad_2022 <- encontrar_grupo_edad(edad_media_2022, unique(Datos_2022_plot$Age.group))

# Gráfico
fig <- plot_ly() %>%
  add_bars(
    data = Datos_2002_plot,
    x = ~VALUE,
    y = ~Age.group,
    orientation = "h",
    name = "2002",
    marker = list(color = colores_laboral_kutxa["Magenta"])
  ) %>%
  # 2022 - derecha
  add_bars(
    data = Datos_2022_plot,
    x = ~VALUE,
    y = ~Age.group,
    orientation = "h",
    name = "2022",
    marker = list(color = colores_laboral_kutxa["Verde"])
  ) %>%
  add_trace(
    x = c(-max(abs(Datos_2002_plot$VALUE)), max(abs(Datos_2022_plot$VALUE))),
    y = c(grupo_edad_2002, grupo_edad_2002),
    type = "scatter",
    mode = "lines",
    line = list(dash = "dash", color = colores_laboral_kutxa["Magenta"], width = 2),
    name = paste("Edad media 2002:", edad_media_2002),
    showlegend = TRUE
  ) %>%
  add_trace(
    x = c(-max(abs(Datos_2002_plot$VALUE)), max(abs(Datos_2022_plot$VALUE))),
    y = c(grupo_edad_2022, grupo_edad_2022),
    type = "scatter",
    mode = "lines",
    line = list(dash = "dash", color = colores_laboral_kutxa["Verde"], width = 2),
    name = paste("Edad media 2022:", edad_media_2022),
    showlegend = TRUE
  ) %>%
  layout(
    barmode = "overlay",
    title = "Pirámide poblacional 2002 vs 2022",
    margin = list(t = 100), 
    xaxis = list(
      title = "Población",
      tickvals = seq(-max(abs(Datos_2002_plot$VALUE)), max(abs(Datos_2022_plot$VALUE)), length.out = 5),
      ticktext = abs(seq(-max(abs(Datos_2002_plot$VALUE)), max(abs(Datos_2022_plot$VALUE)), length.out = 5))
    ),
    yaxis = list(
      title = "Grupo de edad", 
      categoryorder = "array", 
      categoryarray = rev(unique(Datos_2022_plot$Age.group))
    ),
    legend = list(x = 0.8, y = 1)
  )

fig

#################################################
#################################################