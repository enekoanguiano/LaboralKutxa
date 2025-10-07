#1
library(readr)
library(dplyr)
library(tidyr)
library(ggplot2)
library(scales)
#hacer por trimestre y por mes
#----READ----
GDPREAL<-read.csv("C:/Users/garat/Downloads/REAL GDP in millions.csv")
NOMINALGDP<-read.csv("C:/Users/garat/Downloads/NOMINAL GDP in millions.csv")
PERCAPITAGDP<-read.csv("C:/Users/garat/Downloads/GDP PER CAPITA in us dollar.csv")
#CPI<-read.csv("C:/Users/garat/Downloads/Contribution to growth rate, over 1 year, CPI.csv")
#CONSUMER_PRICES<-read.csv("C:/Users/garat/Downloads/Inflation, consumer prices for Canada.csv")
#DEFLATOR<-read.csv("C:/Users/garat/Downloads/Gross Domestic Product Deflator for Canada año base 2015.csv")
#TIPOINTERES<-read.csv("C:/Users/garat/Downloads/Tipo de interes.csv")
#USC_TO_USD<-read.csv("C:/Users/garat/Downloads/Canadian Dollars to U.S. Dollar Spot Exchange Rate.csv")
#RESERVASINTERNACIONALES_SINORO<-read.csv("C:/Users/garat/Downloads/reservas internacionales sin oro.csv")

#----VIEW----
View(GDPREAL)
View(NOMINALGDP)
View(PERCAPITAGDP)
View(CPI)
View(CONSUMER_PRICES)
View(DEFLATOR)
View(TIPOINTERES)
View(USC_TO_USD)
View(RESERVASINTERNACIONALES_SINORO)

#----GDP REAL----
colnames(GDPREAL)[2] <- "CANTIDAD"
GDPREAL$observation_date <- as.Date(GDPREAL$observation_date)

# Crear gráfico de línea 1
ggplot(GDPREAL, aes(x = observation_date, y = CANTIDAD)) +
  geom_line(color = "steelblue", size = 1.2) +
  labs(title = "Evolución del PIB Real (en millones)",
       x = "Fecha",
       y = "PIB Real (millones)") +
  theme_minimal() +
  theme(
    plot.title = element_text(size = 14, face = "bold"),
    axis.title = element_text(size = 12)
  )

#grafico2

ggplot(GDPREAL, aes(x = observation_date, y = CANTIDAD)) +
  geom_area(fill = "#dce6f2", alpha = 0.8) +
  geom_line(color = "#2c3e50", size = 1.3) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(
    labels = scales::comma_format(accuracy = 1)  # Muestra los números completos
  ) +
  labs(
    title = "Evolución del PIB Real (en millones)",
    subtitle = "Serie trimestral — Datos en valores absolutos",
    x = "Año",
    y = "PIB Real (millones)",
    caption = "Fuente: Datos del archivo 'REAL GDP in millions.csv'"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(size = 16, face = "bold", color = "#2c3e50"),
    plot.subtitle = element_text(size = 12, color = "#4b6584"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 11, color = "#2f3640"),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray85", linetype = "dotted"),
    panel.grid.major.x = element_line(color = "gray90", linetype = "dotted"),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 0)
  )

#----GDP NOMINAL----
colnames(NOMINALGDP)[2] <- "CANTIDAD"
NOMINALGDP$observation_date <- as.Date(NOMINALGDP$observation_date)
head(NOMINALGDP)

ggplot(NOMINALGDP, aes(x = observation_date, y = CANTIDAD)) +
  geom_area(fill = "#dce6f2", alpha = 0.8) +
  geom_line(color = "#2c3e50", size = 1.3) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = comma_format(accuracy = 1)) +
  labs(
    title = "Evolución del PIB Nominal (en millones)",
    subtitle = "Serie trimestral — Datos en valores absolutos",
    x = "Año",
    y = "PIB Nominal (millones)",
    caption = "Fuente: 'NOMINAL GDP in millions.csv'"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(size = 16, face = "bold", color = "#2c3e50"),
    plot.subtitle = element_text(size = 12, color = "#4b6584"),
    axis.title = element_text(size = 12, face = "bold"),
    axis.text = element_text(size = 11, color = "#2f3640"),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_line(color = "gray85", linetype = "dotted"),
    panel.grid.major.x = element_line(color = "gray90", linetype = "dotted"),
    plot.caption = element_text(size = 9, color = "gray50", hjust = 0)
  )

ggplot(NOMINALGDP, aes(x = observation_date, y = CANTIDAD)) +
  geom_line(color = "#1e3799", size = 1.2) +
  geom_point(color = "#4a69bd", size = 2) +
  geom_smooth(method = "loess", se = FALSE, color = "#60a3bc", linetype = "dashed") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = comma_format(accuracy = 1)) +
  labs(
    title = "Tendencia del PIB Nominal (LOESS)",
    subtitle = "Con puntos y línea suavizada",
    x = "Año",
    y = "PIB Nominal (millones)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(size = 15, face = "bold", color = "#1e3799"),
    plot.subtitle = element_text(color = "gray40")
  )

ggplot(NOMINALGDP, aes(x = observation_date, y = CANTIDAD, fill = CANTIDAD)) +
  geom_col() +
  scale_fill_gradient(low = "#b0c4de", high = "#1f3c88") +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  scale_y_continuous(labels = comma_format(accuracy = 1)) +
  labs(
    title = "PIB Nominal por Trimestre",
    subtitle = "Gráfico de barras con gradiente azul sobrio",
    x = "Año",
    y = "PIB Nominal (millones)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(size = 15, face = "bold", color = "#1f3c88"),
    plot.subtitle = element_text(color = "gray40"),
    legend.position = "none"
  )
