#2. IPC
#Cargar librerias
library(dplyr)
library(lubridate)
library(tidyr)
library(ggplot2)
library(plotly)
library(lubridate)
library(shiny)
library(VIM)

#Cargar datos
getwd()
Deflactor_PIB<-read.csv("Datos/DatosTransformados/2.IPC/Deflactor_del_PIB.csv")
Precios_importacion<- read.csv("Datos/DatosTransformados/2.IPC/Precios_de_Importación(Indice2000).csv")
Precio_residencias<- read.csv("Datos/DatosTransformados/2.IPC/Precios_de_residencias(ajustadoalainflacion).csv")
Subyacente<-read.csv("Datos/DatosTransformados/2.IPC/Subyacente.csv")

summary(Deflactor_PIB)
summary(Precios_importacion)
summary(Precio_residencias)
summary(Subyacente)


#Deflactor_PIB
Deflactor_PIB_año <- Deflactor_PIB[119:123, ]

#Precio_importacion
#Quitar NAs
Precios_importacion <- kNN(Precios_importacion, 
                           variable = "CANTOT", 
                           k = 5, 
                           imp_var = FALSE)

Precios_importacion_trimestral <- Precios_importacion %>%
  mutate(
    fecha = ymd(observation_date),
    year = year(fecha),
    quarter = quarter(fecha)
  ) %>%
  group_by(year, quarter) %>%
  summarise(
    CANTOT_trimestral = mean(CANTOT, na.rm = TRUE)  
  ) %>%
  ungroup()

names(Precios_importacion_trimestral)[names(Precios_importacion_trimestral) == "quarter"] <- "Trimestre"

Precios_importacion_año <- Precios_importacion[353:367, ]


#Precio_residencias

Precio_residencias_año <- Precio_residencias[119:123, ]


#Subyacente

Subyacente_trimestral <- Subyacente %>%
  mutate(
    fecha = ymd(observation_date),
    year = year(fecha),
    quarter = quarter(fecha)
  ) %>%
  group_by(year, quarter) %>%
  summarise(
    CPGRLE01CAM659N_trimestral = mean(CPGRLE01CAM659N, na.rm = TRUE)
  ) %>%
  ungroup()

names(Subyacente_trimestral)[names(Subyacente_trimestral) == "quarter"] <- "Trimestre"


Subyacente_año <- Subyacente[355:369, ]






#Graficos
#Paleta de colores:
colores_laboral_kutxa <- c("Verde" = "#84BD00", 
                           "Magenta" = "#9B2D20", 
                           "Morado" = "#5F1F5E")

# 1 Deflactor del PIB (trimestral)
Deflactor_PIB <- Deflactor_PIB %>%
  mutate(observation_date = as.Date(observation_date))

plot_ly(Deflactor_PIB, 
        x = ~observation_date, 
        y = ~NGDPDSAIXCAQ, 
        type = 'scatter', 
        mode = 'lines+markers',
        line = list(color = colores_laboral_kutxa["Verde"])) %>%
  layout(
    title = "Deflactor del PIB (Trimestral)",
    margin = list(t = 80),  
    xaxis = list(
      title = "Año",
      tickformat = "%Y"
    ),
    yaxis = list(title = "Índice del PIB")
  )



# 2 Deflactor del PIB (anual)
Deflactor_PIB_año$observation_date <- ymd(Deflactor_PIB_año$observation_date)
Deflactor_PIB_año$year_month <- format(Deflactor_PIB_año$observation_date, "%Y-%m")

plot_ly(Deflactor_PIB_año, 
        x = ~year_month, 
        y = ~NGDPDSAIXCAQ, 
        type = 'bar',
        marker = list(color = colores_laboral_kutxa["Magenta"])) %>%
  layout(
    title = "Deflactor del PIB (Anual)",
    margin = list(t = 80),  
    xaxis = list(title = "Año-Mes"),
    yaxis = list(
      title = "Índice del PIB",
      range = c(
        min(Deflactor_PIB_año$NGDPDSAIXCAQ, na.rm = TRUE) - 2,
        max(Deflactor_PIB_año$NGDPDSAIXCAQ, na.rm = TRUE) + 2
      )
    )
  )



# 3 Precios de Importación (Trimestral)
Precios_importacion_trimestral <- Precios_importacion_trimestral %>%
  mutate(fecha = yq(paste0(year, " Q", Trimestre))) %>%
  arrange(fecha)

plot_ly(Precios_importacion_trimestral, 
        x = ~fecha, 
        y = ~CANTOT_trimestral, 
        type = 'scatter', 
        mode = 'lines+markers',
        line = list(color = colores_laboral_kutxa["Magenta"], width = 2),
        marker = list(color = colores_laboral_kutxa["Morado"], size = 5)) %>%
  layout(
    title = "Precios de Importación (Trimestral)",
    margin = list(t = 80),  
    xaxis = list(
      title = "Año",
      tickformat = "%Y",    
      dtick = "M36"         
    ),
    yaxis = list(title = "Índice de precios (CANTOT)")
  )



# 4 Precios de Importación (Anual)
Precios_importacion_año$observation_date <- ymd(Precios_importacion_año$observation_date)
Precios_importacion_año$year_month <- format(Precios_importacion_año$observation_date, "%Y-%m")

ticks_x <- Precios_importacion_año$year_month[seq(1, nrow(Precios_importacion_año), by = 2)]

plot_ly(Precios_importacion_año, 
        x = ~year_month, 
        y = ~CANTOT, 
        type = 'scatter',
        mode = 'lines+markers',
        line = list(color = colores_laboral_kutxa["Verde"], width = 3),
        marker = list(color = colores_laboral_kutxa["Magenta"], size = 6)) %>%
  layout(
    title = "Precios de Importación (Anual)",
    margin = list(t = 80),  
    xaxis = list(
      title = "Fecha",
      tickvals = ticks_x,  
      ticktext = ticks_x   
    ),
    yaxis = list(title = "Índice de precios")
  )


# 5 Precios de Residencias (Trimestral)
Precio_residencias <- Precio_residencias %>%
  mutate(observation_date = as.Date(observation_date))

plot_ly(Precio_residencias, 
        x = ~observation_date, 
        y = ~QCAR628BIS, 
        type = 'scatter', 
        mode = 'lines',
        line = list(color = colores_laboral_kutxa["Morado"])) %>%
  layout(
    title = "Precios de Residencias (Trimestral, ajustado a inflación)",
    margin = list(t = 80),  
    xaxis = list(
      title = "Año",
      tickformat = "%Y",    
      dtick = "M24"         
    ),
    yaxis = list(title = "Índice ajustado")
  )
# 6 Precios de Residencias (Anual)
Precio_residencias_año$observation_date <- ymd(Precio_residencias_año$observation_date)

plot_ly(Precio_residencias_año, 
        x = ~observation_date, 
        y = ~QCAR628BIS, 
        type = 'bar',
        marker = list(color = colores_laboral_kutxa["Verde"])) %>%
  layout(
    title = "Precios de Residencias (Anual, ajustado a inflación)",
    margin = list(t = 80),  
    xaxis = list(
      title = "Año-Mes",
      tickformat = "%Y-%m",  
      tickangle = -45        
    ),
    yaxis = list(title = "Índice ajustado")
  )

# 7 Subyacente (Trimestral)
Subyacente_trimestral <- Subyacente_trimestral %>%
  mutate(fecha = yq(paste0(year, "Q", Trimestre))) %>%
  arrange(fecha)

plot_ly(Subyacente_trimestral,
        x = ~fecha,
        y = ~CPGRLE01CAM659N_trimestral,
        type = 'scatter',
        mode = 'lines+markers',
        line = list(color = colores_laboral_kutxa["Magenta"], width = 2),
        marker = list(color = colores_laboral_kutxa["Morado"], size = 5)) %>%
  layout(
    title = "Inflación Subyacente (Trimestral)",
    margin = list(t = 80),  
    xaxis = list(
      title = "Año",
      tickformat = "%Y",  
      dtick = "M24"       
    ),
    yaxis = list(title = "Índice subyacente")
  )



# 8 Subyacente (Anual)
Subyacente_año$observation_date <- ymd(Subyacente_año$observation_date)   # convertir a fecha
Subyacente_año$year_month <- format(Subyacente_año$observation_date, "%Y-%m")

plot_ly(Subyacente_año, 
        x = ~year_month, 
        y = ~CPGRLE01CAM659N, 
        type = 'bar',
        marker = list(color = colores_laboral_kutxa["Magenta"])) %>%
  layout(
    title = "Inflación Subyacente (Anual)",
    margin = list(t = 80),  
    xaxis = list(title = "Año-Mes"),
    yaxis = list(title = "Índice subyacente")
  )

#############################################################
#############################################################