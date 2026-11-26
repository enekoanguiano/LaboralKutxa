# RETO 05 – Orange Team (Equipo Naranja) · Laboral Kutxa

🇬🇧 English · [🇪🇸 Español](#reto-05--equipo-naranja--laboral-kutxa-español)

## What is this project about?

Forecasting and macroeconomic analysis for **Laboral Kutxa**, a Basque cooperative bank that is considering an **international expansion**. The client needs reliable forecasts of **GDP** and **CPI (consumer price index)** for foreign countries; the study applies the method to **Canada** and predicts both indicators for the **last quarter of 2022**. The forecasts are then read alongside a macroeconomic study and a banking-sector analysis to produce a recommendation on whether, and how, to enter the Canadian market.

The work follows the full cycle of a data project, all in **R**:

1. **Collect and store** the data: the client's files (quarterly GDP, monthly CPI, money supply, unemployment and stock index), completed with open sources (IMF, World Bank, FRED, Statistics Canada, TheGlobalEconomy) where the client's data was missing.
2. **Clean** the series: type fixes, time-series construction, outlier detection and correction (`tsoutliers`, `tsclean`), and storage in **InfluxDB** for fast time-based queries and to check the series were built correctly.
3. **Explore** the data and **contextualise** it with external variables (GDP, CPI and deflator, monetary and fiscal policy, foreign sector, labour market, social parameters) and the banking sector.
4. **Model** GDP and CPI with several time-series methods and compare them.
5. **Recommend**, discuss the business transformation and the legal and ethical implications.

The original data was provided by the client for the challenge. The full report (PDF) is delivered separately.

---

## Results at a glance

- **Models chosen** (fitted on stationary-transformed series, validated with a train/test split and with time-series cross-validation):
  - **GDP:** ARIMA(1,0,0)(0,0,0)[4], a simple quarterly AR(1).
  - **CPI:** ARIMA(3,0,0)(0,1,0)[4], an AR(3) with seasonal differencing.
  - They beat auto-ARIMA, SARIMA, ARIMAX and VAR in the validation (MAPE ≈ 1.2 % for GDP and ≈ 0.4 % for CPI in the simple validation).
- **Forecast for Q4 2022:** GDP of about **776 billion CAD** and a year-on-year inflation of about **6.9 %**.
- **Comparison with experts and real data:** the CPI forecast is very close to the experts' range (6–7 %) and to the observed value. The **GDP forecast overestimates**: real data show almost no growth in Q4 2022, while the model implies about 3.1 % quarterly growth. This is reported as a limitation, not hidden.
- **Recommendation:** the Canadian banking market is an oligopoly with a recent fall in credit, so competing in traditional products such as mortgages is not advisable. The suggestion is a lighter entry: **digital banking, SME products and alliances with local companies or fintechs**.

---

## What each script does

All scripts are in `Scripts/`. They are numbered by topic.

### `Scripts/Scripts_Preprocesamiento/` (preprocessing)

| File | What it does |
|---|---|
| `Scripts_Preprocesamiento.R` | Reads the client's GDP/CPI file and the exogenous-variables workbook, fixes types, builds the quarterly time series, detects and corrects outliers and saves the clean series as `.rds` files in `Datos/DatosTransformados/`, with diagnostic charts in `Graficos/`. |

**Concepts:** time-series construction with `ts`, outlier detection and replacement (`forecast::tsoutliers`, `tsclean`), imputation of missing quarters, frequency analysis.

### `Scripts/Scripts_AnilisisExploratorio/` (exploratory analysis)

| File | What it does |
|---|---|
| `Analisis_Exploratorio_Datos_Originales.R` | First look at the client's original data: GDP, CPI, unemployment, stock index and money supply. |
| `1.Pib.R` | Real GDP, nominal GDP and GDP per capita of Canada. |
| `2.Ipc.R` | CPI (including core inflation), GDP deflator, import prices and housing prices. |
| `3.Política_monetaria.R` | Short and long-term interest rates, exchange rates (CAD/USD, CAD/EUR) and international reserves. |
| `4.Politica_fiscal.R` | Public spending, public debt and fiscal deficit. |
| `5.Sector_exterior.R` | Exports, imports and balance of payments, as a share of GDP. |
| `6.Mercado_de_trabajo.R` | Unemployment and average wage against inflation. |
| `7.Parametros_sociales_y_estructurales.R` | Gini index, population pyramid and R&D job postings. |
| `Análisis_sector_bancario.R` | Banking sector: assets of the main Canadian banks, credit to the private sector and money-market instruments. |

**Concepts:** interactive charts with `plotly`, macroeconomic indicators and how they relate (inflation and wages, deficit and debt, openness of the economy), sector analysis and market concentration (oligopoly).

### `Scripts/Scripts_Modelos/` (modelling)

| File | What it does |
|---|---|
| `MODELOS PIB.R` | Makes the GDP series stationary and trains/compares the models; produces the Q4 2022 forecast. |
| `MODELOS IPC.R` | Same process for CPI. |

**Concepts:** stationarity (Box-Cox/log, regular and seasonal differencing, ADF, KPSS and Ljung-Box tests), ACF/PACF reading, **auto-ARIMA, manual ARIMA/SARIMA, ARIMAX with exogenous variables and VAR** (`VARselect`), residual checks (white noise), metrics (MAPE, RMSE, MAE, ME, AIC), **temporal cross-validation** and back-transformation of forecasts to original units.

---

## Repository structure

```text
RETO05_NARANJA/
├── Datos/
│   ├── pib_ipc_paises_punto2.csv        # Client data: GDP and CPI by country
│   ├── exogenas_paises_punto2.xlsx      # Client data: exogenous variables
│   └── DatosTransformados/              # Clean series (.rds) and external data by topic
├── Graficos/                            # Charts generated by the scripts
├── Scripts/
│   ├── Scripts_Preprocesamiento/
│   ├── Scripts_AnilisisExploratorio/
│   └── Scripts_Modelos/
├── RETO05_NARANJA.Rproj                 # RStudio project
└── README.md                            # This document (English, then Spanish)
```

## How to run it

Requirements: **R** and **RStudio**. Open `RETO05_NARANJA.Rproj` so that the working directory is the project root, because the scripts use relative paths such as `Datos/DatosTransformados/...`.

Packages used (install with `install.packages()`): `tidyverse`, `dplyr`, `ggplot2`, `plotly`, `lubridate`, `zoo`, `readr`, `readxl`, `openxlsx`, `forecast`/`fpp2`, `tseries`, `vars`, `VIM`, `shiny`, `stringr`, `gridExtra`, `cowplot`, `gt`, `scales`, `webshot`.

Suggested order: preprocessing → exploratory analysis (any order) → models.

The **InfluxDB** step of the report (a virtual machine with InfluxDB and the connection from R) is documented in the report annexes, not in a script of this repository.

## Limitations

- GDP forecasts are a single-quarter prediction; the model **overestimates** real Q4 2022 growth.
- The models rely on a short quarterly history (GDP from 2014, CPI from 2012), which limits what they can capture.
- The study treats one country (Canada) out of the eight the client considered.
- A forecast is not a guarantee: it should be read together with the macroeconomic and banking-sector analysis.

## Authors

Peio Garate, Iñigo Barrenechea, Ander Oquina, Iker Torrecilla, Eneko Anguiano and Maitane Ostolaza (Orange Team), Business Data Analytics, Mondragon Unibertsitatea, 2025-2026.

---
---

# RETO 05 – Equipo Naranja · Laboral Kutxa (Español)

[🇬🇧 English](#reto-05--orange-team-equipo-naranja--laboral-kutxa) · 🇪🇸 Español

## ¿De qué va el proyecto?

Predicción y análisis macroeconómico para **Laboral Kutxa**, una cooperativa de crédito de origen vasco que estudia una **expansión internacional**. El cliente necesita previsiones fiables del **PIB** y del **IPC** (índice de precios al consumo) de otros países; el estudio aplica el método a **Canadá** y predice ambos indicadores para el **último trimestre de 2022**. Las previsiones se leen junto con un estudio macroeconómico y un análisis del sector bancario para recomendar si conviene entrar en el mercado canadiense y cómo.

El trabajo sigue el ciclo completo de un proyecto de datos, todo en **R**:

1. **Recoger y almacenar** los datos: los ficheros del cliente (PIB trimestral, IPC mensual, oferta monetaria, desempleo e índice bursátil), completados con fuentes abiertas (FMI, Banco Mundial, FRED, Statistics Canada, TheGlobalEconomy) donde faltaban datos.
2. **Limpiar** las series: corrección de tipos, construcción de series temporales, detección y corrección de *outliers* (`tsoutliers`, `tsclean`) y almacenamiento en **InfluxDB** para consultas temporales rápidas y para comprobar que las series se construyeron bien.
3. **Explorar** los datos y **contextualizarlos** con variables externas (PIB, IPC y deflactor, política monetaria y fiscal, sector exterior, mercado de trabajo, parámetros sociales) y con el sector bancario.
4. **Modelar** el PIB y el IPC con varios métodos de series temporales y compararlos.
5. **Recomendar**, y reflexionar sobre la transformación del negocio y las implicaciones legales y éticas.

Los datos originales los proporcionó el cliente para el reto. El informe completo (PDF) se entrega aparte.

---

## Resultados en breve

- **Modelos elegidos** (ajustados sobre series transformadas a estacionarias y validados con división train/test y con validación cruzada temporal):
  - **PIB:** ARIMA(1,0,0)(0,0,0)[4], un AR(1) trimestral sencillo.
  - **IPC:** ARIMA(3,0,0)(0,1,0)[4], un AR(3) con diferenciación estacional.
  - Superaron a auto-ARIMA, SARIMA, ARIMAX y VAR en la validación (MAPE ≈ 1,2 % para el PIB y ≈ 0,4 % para el IPC en la validación simple).
- **Predicción del 4.º trimestre de 2022:** PIB de unos **776 mil millones de CAD** e inflación interanual de alrededor del **6,9 %**.
- **Comparación con expertos y datos reales:** la predicción del IPC queda muy cerca del rango de los expertos (6–7 %) y del valor observado. La del **PIB sobreestima**: los datos reales muestran un crecimiento casi nulo en el 4.º trimestre de 2022, mientras que el modelo implica un 3,1 % trimestral. Se recoge como limitación, no se oculta.
- **Recomendación:** el mercado bancario canadiense es un oligopolio y el crédito ha caído recientemente, por lo que no es aconsejable competir en productos tradicionales como las hipotecas. Se propone una entrada más ligera: **banca digital, productos para PYMES y alianzas con empresas locales o fintechs**.

---

## Qué hace cada script

Todos los scripts están en `Scripts/` y se numeran por temas.

### `Scripts/Scripts_Preprocesamiento/`

| Fichero | Qué hace |
|---|---|
| `Scripts_Preprocesamiento.R` | Lee el fichero de PIB/IPC del cliente y el libro de variables exógenas, corrige tipos, construye las series trimestrales, detecta y corrige *outliers* y guarda las series limpias como `.rds` en `Datos/DatosTransformados/`, con gráficos de diagnóstico en `Graficos/`. |

**Conceptos:** construcción de series temporales con `ts`, detección y sustitución de *outliers* (`forecast::tsoutliers`, `tsclean`), imputación de trimestres ausentes, análisis de frecuencias.

### `Scripts/Scripts_AnilisisExploratorio/`

| Fichero | Qué hace |
|---|---|
| `Analisis_Exploratorio_Datos_Originales.R` | Primera mirada a los datos originales del cliente: PIB, IPC, desempleo, índice bursátil y oferta monetaria. |
| `1.Pib.R` | PIB real, PIB nominal y PIB per cápita de Canadá. |
| `2.Ipc.R` | IPC (incluida la inflación subyacente), deflactor del PIB, precios de importación y de vivienda. |
| `3.Política_monetaria.R` | Tipos de interés a corto y largo plazo, tipos de cambio (CAD/USD, CAD/EUR) y reservas internacionales. |
| `4.Politica_fiscal.R` | Gasto público, deuda pública y déficit fiscal. |
| `5.Sector_exterior.R` | Exportaciones, importaciones y balanza de pagos, como porcentaje del PIB. |
| `6.Mercado_de_trabajo.R` | Desempleo y salario medio frente a la inflación. |
| `7.Parametros_sociales_y_estructurales.R` | Índice de Gini, pirámide poblacional y ofertas de empleo en I+D. |
| `Análisis_sector_bancario.R` | Sector bancario: activos de los principales bancos canadienses, crédito al sector privado e instrumentos del mercado monetario. |

**Conceptos:** gráficos interactivos con `plotly`, indicadores macroeconómicos y su relación (inflación y salarios, déficit y deuda, apertura de la economía), análisis sectorial y concentración de mercado (oligopolio).

### `Scripts/Scripts_Modelos/`

| Fichero | Qué hace |
|---|---|
| `MODELOS PIB.R` | Convierte la serie del PIB en estacionaria, entrena y compara los modelos y genera la predicción del 4.º trimestre de 2022. |
| `MODELOS IPC.R` | El mismo proceso para el IPC. |

**Conceptos:** estacionariedad (Box-Cox/logaritmo, diferenciación regular y estacional, pruebas ADF, KPSS y Ljung-Box), lectura de ACF/PACF, **auto-ARIMA, ARIMA/SARIMA manual, ARIMAX con variables exógenas y VAR** (`VARselect`), análisis de residuos (ruido blanco), métricas (MAPE, RMSE, MAE, ME, AIC), **validación cruzada temporal** y reversión de las predicciones a las unidades originales.

---

## Estructura del repositorio

```text
RETO05_NARANJA/
├── Datos/
│   ├── pib_ipc_paises_punto2.csv        # Datos del cliente: PIB e IPC por país
│   ├── exogenas_paises_punto2.xlsx      # Datos del cliente: variables exógenas
│   └── DatosTransformados/              # Series limpias (.rds) y datos externos por temas
├── Graficos/                            # Gráficos generados por los scripts
├── Scripts/
│   ├── Scripts_Preprocesamiento/
│   ├── Scripts_AnilisisExploratorio/
│   └── Scripts_Modelos/
├── RETO05_NARANJA.Rproj                 # Proyecto de RStudio
└── README.md                            # Este documento (inglés y, debajo, español)
```

## Cómo ejecutarlo

Requisitos: **R** y **RStudio**. Abre `RETO05_NARANJA.Rproj` para que el directorio de trabajo sea la raíz del proyecto, porque los scripts usan rutas relativas del tipo `Datos/DatosTransformados/...`.

Paquetes usados (se instalan con `install.packages()`): `tidyverse`, `dplyr`, `ggplot2`, `plotly`, `lubridate`, `zoo`, `readr`, `readxl`, `openxlsx`, `forecast`/`fpp2`, `tseries`, `vars`, `VIM`, `shiny`, `stringr`, `gridExtra`, `cowplot`, `gt`, `scales`, `webshot`.

Orden sugerido: preprocesamiento → análisis exploratorio (en cualquier orden) → modelos.

El paso de **InfluxDB** del informe (una máquina virtual con InfluxDB y la conexión desde R) está documentado en los anexos del informe, no en un script de este repositorio.

## Limitaciones

- Las predicciones del PIB son de un solo trimestre; el modelo **sobreestima** el crecimiento real del 4.º trimestre de 2022.
- Los modelos se apoyan en un histórico trimestral corto (PIB desde 2014, IPC desde 2012), lo que limita lo que pueden captar.
- El estudio trata un país (Canadá) de los ocho que consideraba el cliente.
- Una predicción no es una garantía: debe leerse junto con el análisis macroeconómico y del sector bancario.

## Autores

Peio Garate, Iñigo Barrenechea, Ander Oquina, Iker Torrecilla, Eneko Anguiano y Maitane Ostolaza (Equipo Naranja), Business Data Analytics, Mondragon Unibertsitatea, 2025-2026.
