# --- 1. Librerías ---
library(readr)
library(dplyr)
library(ggplot2)

# --- 2. Cargar datos ---
pib_ipc <- read_csv("C:/Users/garat/Downloads/pib_ipc_paises_punto2(1).csv")
exogenas <- read_csv("C:/Users/garat/Downloads/exogenas_paises_punto2(1).csv")

# --- 3. Filtrar Canada ---
canada_pib <- pib_ipc %>% filter(Country == "Canada")
canada_exog <- exogenas %>% filter(Country == "Canada")

# --- 4. Unir tablas ---
canada <- inner_join(canada_pib, canada_exog, by = c("Country", "Year", "Month"))

# --- 5. Seleccionar variables principales ---
canada_clean <- canada %>%
  select(
    Year,
    PIB = `GDP billion currency units`,
    IPC = `Consumer Price Index (CPI)`,
    Desempleo = `Unemployment rate percent`,
    Bolsa = `Stock market index`,
    Dinero = `Money supply billion currency units`
  )

# --- 6. Resumen estadístico ---
summary(canada_clean)

# ---  1. PIB a lo largo del tiempo ---
ggplot(canada_clean, aes(x = Year, y = PIB)) +
  geom_line(color = "steelblue", size = 1.2) +
  geom_point(size = 2) +
  labs(title = " Evolución del PIB en Canadá", x = "Año", y = "PIB (miles de millones)") +
  theme_minimal()

# ---  2. Distribución del PIB ---
ggplot(canada_clean, aes(x = PIB)) +
  geom_histogram(fill = "steelblue", bins = 20, color = "white") +
  labs(title = " Distribución del PIB", x = "PIB", y = "Frecuencia") +
  theme_minimal()

# ---  3. IPC a lo largo del tiempo ---
ggplot(canada_clean, aes(x = Year, y = IPC)) +
  geom_line(color = "firebrick", size = 1.2) +
  geom_point(size = 2) +
  labs(title = "📈 Evolución del IPC en Canadá", x = "Año", y = "IPC") +
  theme_minimal()

# ---  4. Boxplot del IPC (variabilidad) ---
ggplot(canada_clean, aes(y = IPC)) +
  geom_boxplot(fill = "firebrick", alpha = 0.6) +
  labs(title = " Distribución y valores atípicos del IPC", y = "IPC") +
  theme_minimal()

# ---  5. Desempleo a lo largo del tiempo ---
ggplot(canada_clean, aes(x = Year, y = Desempleo)) +
  geom_line(color = "forestgreen", size = 1.2) +
  geom_point(size = 2) +
  labs(title = " Evolución del desempleo en Canadá", x = "Año", y = "Tasa de desempleo (%)") +
  theme_minimal()

# ---  6. Histograma del desempleo ---
ggplot(canada_clean, aes(x = Desempleo)) +
  geom_histogram(fill = "forestgreen", bins = 15, color = "white") +
  labs(title = " Distribución del desempleo", x = "Desempleo (%)", y = "Frecuencia") +
  theme_minimal()

# ---  7. Índice bursátil a lo largo del tiempo ---
ggplot(canada_clean, aes(x = Year, y = Bolsa)) +
  geom_line(color = "purple", size = 1.2) +
  geom_point(size = 2) +
  labs(title = " Índice bursátil canadiense", x = "Año", y = "Índice") +
  theme_minimal()

# ---  8. Oferta monetaria a lo largo del tiempo ---
ggplot(canada_clean, aes(x = Year, y = Dinero)) +
  geom_line(color = "darkorange", size = 1.2) +
  geom_point(size = 2) +
  labs(title = " Oferta monetaria en Canadá", x = "Año", y = "Billones") +
  theme_minimal()

# ---  9. Relación PIB vs IPC ---
ggplot(canada_clean, aes(x = PIB, y = IPC)) +
  geom_point(color = "royalblue", size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = "black", se = FALSE) +
  labs(title = " Relación entre PIB e IPC", x = "PIB", y = "IPC") +
  theme_minimal()

# ---  10. Relación Desempleo vs Bolsa ---
ggplot(canada_clean, aes(x = Desempleo, y = Bolsa)) +
  geom_point(color = "darkred", size = 3, alpha = 0.7) +
  geom_smooth(method = "lm", color = "black", se = FALSE) +
  labs(title = " Relación entre desempleo e índice bursátil", x = "Desempleo (%)", y = "Bolsa") +
  theme_minimal()

