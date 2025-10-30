library(readr)
library(dplyr)
library(ggplot2)
library(plotly)

# --- 2. Paleta Laboral Kutxa ---
colores_laboral_kutxa <- c(
  "Verde" = "#84BD00",
  "Magenta" = "#9B2D20",
  "Morado" = "#5F1F5E"
)

pib_ipc <- read.csv("Datos/DatosOriginales/pib_ipc_paises_punto2.csv")
exogenas <- read.csv("Datos/DatosOriginales/exogenas_paises_punto2.csv")


canada_pib <- pib_ipc %>% filter(Country == "Canada")
canada_exog <- exogenas %>% filter(Country == "Canada")

# Unir tablas
canada <- inner_join(canada_pib, canada_exog, by = c("Country", "Year", "Month"))
colnames(canada)


#variables principales 
canada_clean <- canada %>%
  select(
    Year,
    PIB = GDP.billion.currency.units,
    IPC = Consumer.Price.Index..CPI.,
    Desempleo = Unemployment.rate.percent,
    Bolsa = Stock.market.index,
    Dinero = Money.supply.billion.currency.units
  )

# Resumen estadístico 
summary(canada_clean)

# ---  1. PIB a lo largo del tiempo ---
p1 <- plot_ly(canada_clean, x = ~Year, y = ~PIB, type = 'scatter', mode = 'lines+markers',
              line = list(color = colores_laboral_kutxa["Verde"], width = 2),
              marker = list(color = colores_laboral_kutxa["Verde"], size = 6)) %>%
  layout(
    title = list(text = "Evolución del PIB en Canadá"),
    xaxis = list(title = "Año"),
    yaxis = list(title = "PIB (miles de millones)"),
    margin = list(t = 60)
  )

# ---  2. Distribución del PIB  ---
p2 <- ggplot(canada_clean, aes(x = PIB)) +
  geom_histogram(fill = colores_laboral_kutxa["Verde"], bins = 20, color = "white") +
  labs(title = "Distribución del PIB", x = "PIB", y = "Frecuencia") +
  theme_minimal() +
  theme(
    plot.title = element_text(margin = margin(t = 10, b = 15)),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

# ---  3. IPC a lo largo del tiempo ---
p3 <- plot_ly(canada_clean, x = ~Year, y = ~IPC, type = 'scatter', mode = 'lines+markers',
              line = list(color = colores_laboral_kutxa["Verde"], width = 2),
              marker = list(color = colores_laboral_kutxa["Verde"], size = 6)) %>%
  layout(
    title = list(text = "Evolución del IPC en Canadá"),
    xaxis = list(title = "Año"),
    yaxis = list(title = "IPC"),
    margin = list(t = 60)
  )

# ---  4. Boxplot del IPC  ---
p4 <- ggplot(canada_clean, aes(y = IPC)) +
  geom_boxplot(fill = colores_laboral_kutxa["Magenta"], alpha = 0.6) +
  labs(title = "Distribución y valores atípicos del IPC", y = "IPC") +
  theme_minimal() +
  theme(
    plot.title = element_text(margin = margin(t = 10, b = 15)),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

# ---  5. Desempleo a lo largo del tiempo  ---
p5 <- plot_ly(canada_clean, x = ~Year, y = ~Desempleo, type = 'scatter', mode = 'lines+markers',
              line = list(color = colores_laboral_kutxa["Magenta"], width = 2),
              marker = list(color = colores_laboral_kutxa["Magenta"], size = 6)) %>%
  layout(
    title = list(text = "Evolución del desempleo en Canadá"),
    xaxis = list(title = "Año"),
    yaxis = list(title = "Tasa de desempleo (%)"),
    margin = list(t = 60)
  )

# ---  6. Histograma del desempleo  ---
p6 <- plot_ly(canada_clean, x = ~Desempleo, type = 'histogram', nbinsx = 15,
              marker = list(color = colores_laboral_kutxa["Magenta"], line = list(color = "white", width = 1))) %>%
  layout(
    title = list(text = "Distribución del desempleo"),
    xaxis = list(title = "Desempleo (%)"),
    yaxis = list(title = "Frecuencia"),
    margin = list(t = 60)
  )

# ---  7. Índice bursátil a lo largo del tiempo  ---
p7 <- plot_ly(canada_clean, x = ~Year, y = ~Bolsa, type = 'scatter', mode = 'lines+markers',
              line = list(color = colores_laboral_kutxa["Morado"], width = 2),
              marker = list(color = colores_laboral_kutxa["Morado"], size = 6)) %>%
  layout(
    title = list(text = "Índice bursátil canadiense"),
    xaxis = list(title = "Año"),
    yaxis = list(title = "Índice"),
    margin = list(t = 60)
  )

# ---  8. Oferta monetaria a lo largo del tiempo  ---
p8 <- plot_ly(canada_clean, x = ~Year, y = ~Dinero, type = 'scatter', mode = 'lines+markers',
              line = list(color = colores_laboral_kutxa["Morado"], width = 2),
              marker = list(color = colores_laboral_kutxa["Morado"], size = 6)) %>%
  layout(
    title = list(text = "Oferta monetaria en Canadá"),
    xaxis = list(title = "Año"),
    yaxis = list(title = "Billones"),
    margin = list(t = 60)
  )

# ---  9. Relación PIB vs IPC  ---
p9 <- ggplot(canada_clean, aes(x = PIB, y = IPC)) +
  geom_point(color = colores_laboral_kutxa["Verde"], size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = colores_laboral_kutxa["Morado"], se = FALSE) +
  labs(title = "Relación entre PIB e IPC", x = "PIB", y = "IPC") +
  theme_minimal() +
  theme(
    plot.title = element_text(margin = margin(t = 10, b = 15)),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

# --- 10. Relación Desempleo vs Bolsa  ---
p10 <- ggplot(canada_clean, aes(x = Desempleo, y = Bolsa)) +
  geom_point(color = colores_laboral_kutxa["Magenta"], size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = colores_laboral_kutxa["Morado"], se = FALSE) +
  labs(title = "Relación entre desempleo e índice bursátil", x = "Desempleo (%)", y = "Bolsa") +
  theme_minimal() +
  theme(
    plot.title = element_text(margin = margin(t = 10, b = 15)),
    plot.margin = margin(t = 10, r = 10, b = 10, l = 10)
  )

#gráficos
p1
p2
p3
p4
p5
p6
p7
p8
p9
p10