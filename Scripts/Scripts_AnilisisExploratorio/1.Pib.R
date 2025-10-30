library(plotly)
library(tidyverse)
library(lubridate)
library(zoo)
library(scales)

# ======================================================
# Paleta Laboral Kutxa
# ======================================================
col_morado       <- "#5F1F5E"   
col_magenta      <- "#9B2D20"   
col_verde        <- "#84BD00"   

# Transparencias
col_verde_pos    <- rgb(132, 189, 0, 0.6, maxColorValue = 255)
col_rojo_neg     <- rgb(155, 45, 32, 0.6, maxColorValue = 255)
col_relleno_pos  <- rgb(132, 189, 0, 0.2, maxColorValue = 255)

col_fondo <- "#FFFFFF"

# ======================================================
# Lectura de datos
# ======================================================

GDPREAL <- read.csv("Datos/DatosTransformados/1.Pib/REAL_GDP.csv")
NOMINALGDP <- read.csv("Datos/DatosTransformados/1.Pib/NOMINAL_GDP.csv")
PERCAPITAGDP <- read.csv("Datos/DatosTransformados/1.Pib/GDP_PER_CAPITA.csv")

# ======================================================
# Función para agregar trimestre y variación
# ======================================================
add_quarter <- function(df, value_col) {
  df %>%
    rename(Periodo = observation_date, Value = value_col) %>%
    mutate(
      Periodo = as.Date(Periodo),
      Year    = year(Periodo),
      Quarter = quarter(Periodo),
      Periodo_Trimestre = paste0(Year, "-Q", Quarter),
      Variacion_Trimestral = 100 * (Value / lag(Value) - 1),
      YoY     = 100 * (Value / lag(Value, 4) - 1),
      MA4     = rollmean(Value, 4, fill = NA, align = "right"),
      color   = ifelse(Variacion_Trimestral >= 0, col_verde_pos, col_rojo_neg)
    )
}

# ======================================================
# PIB REAL
# ======================================================
df_real <- add_quarter(GDPREAL, 2)

# Etiquetas: una por año, luego filtramos cada 2 años
ticks_real <- df_real %>% filter(Quarter == 1)
ticks_real <- ticks_real[seq(1, nrow(ticks_real), by = 2), ]  # cada 2 años

# ------------------------------------------------------
# Gráfico 1: Evolución Trimestral del PIB Real
# ------------------------------------------------------
fig_real_line <- plot_ly(
  df_real, x = ~Periodo, y = ~Value, type = 'scatter', mode = 'lines+markers',
  text = ~paste("Año-Trimestre:", Periodo_Trimestre,
                "<br>PIB Real:", round(Value,0),
                "<br>Variación Trimestral:", round(Variacion_Trimestral,2), "%"),
  hoverinfo = 'text',
  line = list(color = col_morado, width = 2),
  marker = list(color = col_magenta, size = 6)
) %>%
  layout(
    title = "Evolución Trimestral del PIB Real",
    xaxis = list(title = "Trimestre",
                 tickvals = ticks_real$Periodo,
                 ticktext = ticks_real$Year,
                 tickangle = -45),
    yaxis = list(title = "PIB Real (niveles)"),
    plot_bgcolor = col_fondo, paper_bgcolor = col_fondo
  )

# ------------------------------------------------------
# Gráfico 2: Bubble chart PIB Real (más claro → cada 5 años)
# ------------------------------------------------------
ticks_real5 <- ticks_real[seq(1, nrow(ticks_real), by = 2), ]  
df_real_anim <- df_real %>%
  mutate(Frame = as.character(Quarter)) %>%  
  bind_rows(
    df_real %>% mutate(Frame = "Total")      
  )

# gráfico
fig_real_bubble <- plot_ly(
  data = df_real_anim,
  x = ~Year,
  y = ~Variacion_Trimestral,
  size = ~Value,
  color = ~Variacion_Trimestral,
  frame = ~Frame,  
  text = ~paste(
    "Año:", Year,
    "<br>PIB:", round(Value, 0),
    "<br>Variación QoQ:", round(Variacion_Trimestral, 2), "%"
  ),
  type = 'scatter',
  mode = 'markers',
  marker = list(sizemode = 'area', opacity = 0.8),
  colors = c(col_rojo_neg, col_verde_pos)
) %>%
  layout(
    title = "PIB Trimestral: Crecimiento vs Año (burbujas = tamaño del PIB)",
    xaxis = list(title = "Año"),
    yaxis = list(title = "Crecimiento QoQ (%)"),
    plot_bgcolor = col_fondo,
    paper_bgcolor = col_fondo
  )

# ------------------------------------------------------
# Gráfico 3: Media móvil PIB Real (cada 2 años)
# ------------------------------------------------------
fig_real_ma <- plot_ly() %>%
  add_trace(data=df_real, x=~Periodo, y=~Value, type='scatter', mode='lines',
            line=list(color=col_morado, width=2), name="PIB Real") %>%
  add_trace(data=df_real, x=~Periodo, y=~MA4, type='scatter', mode='lines',
            line=list(color=col_magenta, width=3), name="Media móvil (4 trimestres)") %>%
  layout(
    title="Tendencia suavizada del PIB Real",
    xaxis=list(title="Trimestre",
               tickvals=ticks_real$Periodo,
               ticktext=ticks_real$Year,
               tickangle=-45),
    yaxis=list(title="PIB Real"),
    hovermode="x unified",
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

# ------------------------------------------------------
# Gráfico 4: Variación trimestral PIB Real (cada 5 años)
# ------------------------------------------------------
fig_real_var <- plot_ly(
  df_real, x=~Periodo, y=~Variacion_Trimestral, type='scatter', mode='lines',
  fill='tozeroy', fillcolor=col_relleno_pos,
  line=list(color=col_morado, width=2),
  text=~paste("Año-Trimestre:", Periodo_Trimestre,
              "<br>Variación Trimestral:", round(Variacion_Trimestral,2), "%"),
  hoverinfo='text'
) %>%
  add_markers(x=~Periodo, y=~Variacion_Trimestral,
              marker=list(size=6, color=df_real$color), hoverinfo='text') %>%
  layout(
    title="Variación trimestral del PIB Real (%)",
    xaxis=list(title="Trimestre",
               tickvals=ticks_real5$Periodo,
               ticktext=ticks_real5$Year,
               tickangle=-45),
    yaxis=list(title="Variación Trimestral (%)"),
    shapes=list(list(type="line", x0=min(df_real$Periodo), x1=max(df_real$Periodo),
                     y0=0, y1=0, line=list(color=col_morado, width=1))),
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

#gráficos PIB Real
fig_real_line
fig_real_bubble
fig_real_ma
fig_real_var

# ======================================================
# PIB NOMINAL
# ======================================================
df_nom <- add_quarter(NOMINALGDP, 2)
ticks_nom <- df_nom %>% filter(Quarter == 1)
ticks_nom <- ticks_nom[seq(1, nrow(ticks_nom), by = 2), ]

fig_nom_total <- plot_ly(
  df_nom, x=~Periodo, y=~Value, type='scatter', mode='lines+markers',
  line=list(color=col_morado, width=3),
  marker=list(color=col_magenta, size=6),
  text=~paste("Año-Trimestre:", Periodo_Trimestre,
              "<br>PIB Nominal:", round(Value,0)),
  hoverinfo='text'
) %>%
  layout(
    title="Evolución del PIB Nominal",
    xaxis=list(title="Trimestre",
               tickvals=ticks_nom$Periodo,
               ticktext=ticks_nom$Year,
               tickangle=-45),
    yaxis=list(title="PIB Nominal"),
    hovermode="x unified",
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

fig_nom_var <- plot_ly(
  df_nom, x=~Periodo, y=~Variacion_Trimestral, type='scatter', mode='lines',
  fill='tozeroy', fillcolor=col_relleno_pos,
  line=list(color=col_morado, width=2),
  text=~paste("Año-Trimestre:", Periodo_Trimestre,
              "<br>Variación Trimestral:", round(Variacion_Trimestral,2), "%"),
  hoverinfo='text'
) %>%
  add_markers(x=~Periodo, y=~Variacion_Trimestral,
              marker=list(size=6, color=df_nom$color), hoverinfo='text') %>%
  layout(
    title="Variación trimestral del PIB Nominal (%)",
    xaxis=list(title="Trimestre",
               tickvals=ticks_nom$Periodo,
               ticktext=ticks_nom$Year,
               tickangle=-45),
    yaxis=list(title="Variación Trimestral (%)"),
    shapes=list(list(type="line", x0=min(df_nom$Periodo), x1=max(df_nom$Periodo),
                     y0=0, y1=0, line=list(color=col_morado, width=1))),
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

fig_nom_ma <- plot_ly() %>%
  add_trace(data=df_nom, x=~Periodo, y=~Value, type='scatter', mode='lines',
            line=list(color=col_morado, width=2), name="PIB Nominal") %>%
  add_trace(data=df_nom, x=~Periodo, y=~MA4, type='scatter', mode='lines',
            line=list(color=col_magenta, width=3), name="Media móvil (4 trimestres)") %>%
  layout(
    title="Tendencia suavizada PIB Nominal",
    xaxis=list(title="Trimestre",
               tickvals=ticks_nom$Periodo,
               ticktext=ticks_nom$Year,
               tickangle=-45),
    yaxis=list(title="PIB Nominal"),
    hovermode="x unified",
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

fig_nom_total
fig_nom_var
fig_nom_ma

# ======================================================
# PIB PER CÁPITA
# ======================================================
df_pc <- add_quarter(PERCAPITAGDP, 2)
ticks_pc <- df_pc %>% filter(Quarter == 1)
ticks_pc <- ticks_pc[seq(1, nrow(ticks_pc), by = 5), ]  

fig_pc_line <- plot_ly(
  df_pc, x=~Periodo, y=~Value, type='scatter', mode='lines+markers',
  line=list(color=col_morado, width=3),
  marker=list(color=col_magenta, size=6),
  text=~paste("Año-Trimestre:", Periodo_Trimestre,
              "<br>PIB per cápita:", round(Value,0),
              "<br>Variación Trimestral:", round(Variacion_Trimestral,2), "%"),
  hoverinfo='text'
) %>%
  layout(
    title="Evolución PIB per cápita",
    xaxis=list(title="Trimestre",
               tickvals=ticks_pc$Periodo,
               ticktext=ticks_pc$Year,
               tickangle=-45),
    yaxis=list(title="PIB per cápita (USD)"),
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

# ---- 3. Bubble chart animado

fig_bubble <- plot_ly(
  data = df_pc,
  x = ~Year,
  y = ~Variacion_Trimestral,      
  size = ~Value,                  
  color = ~Variacion_Trimestral, 
  frame = ~Quarter,               
  text = ~paste(
    "Año:", Year,
    "<br>PIB per cápita:", round(Value, 0),
    "<br>Crecimiento QoQ:", round(Variacion_Trimestral, 2), "%"
  ),
  type = 'scatter',
  mode = 'markers',
  marker = list(
    sizemode = 'area',
    opacity = 0.8
  ),
  colors = c(col_rojo_neg, col_verde_pos)  
) %>%
  layout(
    title = "PIB per cápita: Crecimiento vs Año (burbujas = tamaño del PIB)",
    xaxis = list(title = "Año"),
    yaxis = list(title = "Crecimiento QoQ (%)"),
    plot_bgcolor = col_fondo,
    paper_bgcolor = col_fondo
  )



fig_pc_ma <- plot_ly() %>%
  add_trace(data=df_pc, x=~Periodo, y=~Value, type='scatter', mode='lines',
            line=list(color=col_morado, width=2), name="PIB per cápita") %>%
  add_trace(data=df_pc, x=~Periodo, y=~MA4, type='scatter', mode='lines',
            line=list(color=col_magenta, width=3), name="Media móvil (4 trimestres)") %>%
  layout(
    title="Tendencia suavizada PIB per cápita",
    xaxis=list(title="Trimestre",
               tickvals=ticks_pc$Periodo,
               ticktext=ticks_pc$Year,
               tickangle=-45),
    yaxis=list(title="PIB per cápita (USD)"),
    hovermode="x unified",
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

fig_pc_var <- plot_ly(
  df_pc, x=~Periodo, y=~Variacion_Trimestral, type='scatter', mode='lines',
  fill='tozeroy', fillcolor=col_relleno_pos,
  line=list(color=col_morado, width=2),
  text=~paste("Año-Trimestre:", Periodo_Trimestre,
              "<br>Variación Trimestral:", round(Variacion_Trimestral,2), "%"),
  hoverinfo='text'
) %>%
  add_markers(x=~Periodo, y=~Variacion_Trimestral,
              marker=list(size=6, color=df_pc$color), hoverinfo='text') %>%
  layout(
    title="Variación trimestral PIB per cápita (%)",
    xaxis=list(title="Trimestre",
               tickvals=ticks_pc$Periodo,
               ticktext=ticks_pc$Year,
               tickangle=-45),
    yaxis=list(title="Variación Trimestral (%)"),
    shapes=list(list(type="line", x0=min(df_pc$Periodo), x1=max(df_pc$Periodo),
                     y0=0, y1=0, line=list(color=col_morado, width=1))),
    plot_bgcolor=col_fondo, paper_bgcolor=col_fondo
  )

fig_pc_line
fig_bubble
fig_pc_ma
fig_pc_var