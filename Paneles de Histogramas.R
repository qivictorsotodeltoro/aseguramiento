# ============================================================
# Producción de paneles de histogramas mensuales (3x2)
# Congelamiento de objetos Plotly para uso en R Markdown / Quarto
# ============================================================


# ------------------------------------------------------------
# 1. Configuración del entorno
# ------------------------------------------------------------

# Locale (acentos y codificación en sistemas Windows)
Sys.setlocale("LC_CTYPE", "Spanish_Mexico.utf8")

# Librerías necesarias
library(readxl)
library(plotly)


# ------------------------------------------------------------
# 2. Carga de datos
# ------------------------------------------------------------

# Selección manual del archivo de datos
archivo <- file.choose()

# Lectura del archivo Excel
datos <- read_xlsx(archivo)

# Inspección visual opcional
View(datos)


# ------------------------------------------------------------
# 3. Simulación de caudal (m³)
#    Serie pseudo-realista para pruebas y visualización
# ------------------------------------------------------------

set.seed(123)  # Reproducibilidad

m3 <- cumsum(rnorm(144, mean = 0, sd = 1.5)) + 60
m3 <- round(m3, 2)

# Se agrega como nueva columna al data frame
datos$m3 <- m3


# ------------------------------------------------------------
# 4. Segmentación mensual (24 observaciones por mes)
#    Se eliminan NA y se asegura tipo numérico
# ------------------------------------------------------------

# ---- pH -----------------------------------------------------
pH.mes1 <- as.numeric(na.omit(datos[1:24,    6]))
pH.mes2 <- as.numeric(na.omit(datos[25:48,   6]))
pH.mes3 <- as.numeric(na.omit(datos[49:72,   6]))
pH.mes4 <- as.numeric(na.omit(datos[73:96,   6]))
pH.mes5 <- as.numeric(na.omit(datos[97:120,  6]))
pH.mes6 <- as.numeric(na.omit(datos[121:144, 6]))

# ---- DBO afluente ------------------------------------------
dbo.af.mes1 <- as.numeric(na.omit(datos[1:24,    7]))
dbo.af.mes2 <- as.numeric(na.omit(datos[25:48,   7]))
dbo.af.mes3 <- as.numeric(na.omit(datos[49:72,   7]))
dbo.af.mes4 <- as.numeric(na.omit(datos[73:96,   7]))
dbo.af.mes5 <- as.numeric(na.omit(datos[97:120,  7]))
dbo.af.mes6 <- as.numeric(na.omit(datos[121:144, 7]))

# ---- SST afluente ------------------------------------------
sst.af.mes1 <- as.numeric(na.omit(datos[1:24,    8]))
sst.af.mes2 <- as.numeric(na.omit(datos[25:48,   8]))
sst.af.mes3 <- as.numeric(na.omit(datos[49:72,   8]))
sst.af.mes4 <- as.numeric(na.omit(datos[73:96,   8]))
sst.af.mes5 <- as.numeric(na.omit(datos[97:120,  8]))
sst.af.mes6 <- as.numeric(na.omit(datos[121:144, 8]))

# ---- DBO efluente ------------------------------------------
dbo.ef.mes1 <- as.numeric(na.omit(datos[1:24,    9]))
dbo.ef.mes2 <- as.numeric(na.omit(datos[25:48,   9]))
dbo.ef.mes3 <- as.numeric(na.omit(datos[49:72,   9]))
dbo.ef.mes4 <- as.numeric(na.omit(datos[73:96,   9]))
dbo.ef.mes5 <- as.numeric(na.omit(datos[97:120,  9]))
dbo.ef.mes6 <- as.numeric(na.omit(datos[121:144, 9]))

# ---- Oxígeno disuelto efluente -----------------------------
od.ef.mes1 <- as.numeric(na.omit(datos[1:24,    10]))
od.ef.mes2 <- as.numeric(na.omit(datos[25:48,   10]))
od.ef.mes3 <- as.numeric(na.omit(datos[49:72,   10]))
od.ef.mes4 <- as.numeric(na.omit(datos[73:96,   10]))
od.ef.mes5 <- as.numeric(na.omit(datos[97:120,  10]))
od.ef.mes6 <- as.numeric(na.omit(datos[121:144, 10]))

# ---- Turbidez efluente -------------------------------------
tbz.ef.mes1 <- as.numeric(na.omit(datos[1:24,    11]))
tbz.ef.mes2 <- as.numeric(na.omit(datos[25:48,   11]))
tbz.ef.mes3 <- as.numeric(na.omit(datos[49:72,   11]))
tbz.ef.mes4 <- as.numeric(na.omit(datos[73:96,   11]))
tbz.ef.mes5 <- as.numeric(na.omit(datos[97:120,  11]))
tbz.ef.mes6 <- as.numeric(na.omit(datos[121:144, 11]))

# ---- Caudal ------------------------------------------------
m3.mes1 <- as.numeric(na.omit(datos[1:24,    12]))
m3.mes2 <- as.numeric(na.omit(datos[25:48,   12]))
m3.mes3 <- as.numeric(na.omit(datos[49:72,   12]))
m3.mes4 <- as.numeric(na.omit(datos[73:96,   12]))
m3.mes5 <- as.numeric(na.omit(datos[97:120,  12]))
m3.mes6 <- as.numeric(na.omit(datos[121:144, 12]))


# ------------------------------------------------------------
# 5. Función de panel 1x2 (histograma + densidad)
# ------------------------------------------------------------

panel_1x2 <- function(x1, x2, nombre_variable, meses = c("Mes 1", "Mes 2")) {
  
  hist_dens <- function(x) {
    dens <- density(x)
    
    plot_ly() %>%
      add_histogram(
        x = x,
        histnorm = "probability density",
        marker = list(color = "#265129"),
        opacity = 0.6,
        showlegend = FALSE
      ) %>%
      add_lines(
        x = dens$x,
        y = dens$y,
        line = list(color = "black", width = 2),
        showlegend = FALSE
      ) %>%
      layout(
        margin = list(l = 50, r = 30, t = 30, b = 40),
        xaxis = list(title = ""),
        yaxis = list(title = "")
      )
  }
  
  p <- subplot(
    hist_dens(x1),
    hist_dens(x2),
    nrows = 1,
    shareX = FALSE,
    shareY = FALSE
  )
  
  layout(
    p,
    title = list(
      text = nombre_variable,
      x = 0.02
    ),
    annotations = list(
      list(
        text = meses[1],
        x = 0.25, y = 0.95,
        xref = "paper", yref = "paper",
        showarrow = FALSE,
        font = list(size = 13, color = "#265129")
      ),
      list(
        text = meses[2],
        x = 0.75, y = 0.95,
        xref = "paper", yref = "paper",
        showarrow = FALSE,
        font = list(size = 13, color = "#265129")
      )
    ),
    width  = 750,
    height = 420,
    margin = list(t = 80)
  )
}



# ============================================================
# Paneles 1x2 por mes: SST afluente y Caudal (m³)
# Cada panel = histograma SST + histograma m3 de un mismo mes
# ============================================================

# ---- Mes 1 ----
p_mes1 <- panel_1x2(sst.af.mes1, m3.mes1, "Mes 1", c("SST afluente (mg/L)", "Caudal (m³)"))
saveRDS(p_mes1, "panel_mes1.rds")

# ---- Mes 2 ----
p_mes2 <- panel_1x2(sst.af.mes2, m3.mes2, "Mes 2", c("SST afluente (mg/L)", "Caudal (m³)"))
saveRDS(p_mes2, "panel_mes2.rds")

# ---- Mes 3 ----
p_mes3 <- panel_1x2(sst.af.mes3, m3.mes3, "Mes 3", c("SST afluente (mg/L)", "Caudal (m³)"))
saveRDS(p_mes3, "panel_mes3.rds")

# ---- Mes 4 ----
p_mes4 <- panel_1x2(sst.af.mes4, m3.mes4, "Mes 4", c("SST afluente (mg/L)", "Caudal (m³)"))
saveRDS(p_mes4, "panel_mes4.rds")

# ---- Mes 5 ----
p_mes5 <- panel_1x2(sst.af.mes5, m3.mes5, "Mes 5", c("SST afluente (mg/L)", "Caudal (m³)"))
saveRDS(p_mes5, "panel_mes5.rds")

# ---- Mes 6 ----
p_mes6 <- panel_1x2(sst.af.mes6, m3.mes6, "Mes 6", c("SST afluente (mg/L)", "Caudal (m³)"))
saveRDS(p_mes6, "panel_mes6.rds")




# ------------------------------------------------------------
# 7. Generación de paneles
# ------------------------------------------------------------

saveRDS(p_sst_12, "sst_panel_12.rds")
saveRDS(p_sst_34, "sst_panel_34.rds")
saveRDS(p_sst_56, "sst_panel_56.rds")



# ------------------------------------------------------------
# 8. Congelamiento de objetos para uso posterior
# ------------------------------------------------------------

saveRDS(p_pH,     "p_panel_pH.rds")
saveRDS(p_dbo_af, "p_panel_dbo_af.rds")
saveRDS(p_sst_af, "p_panel_sst_af.rds")
saveRDS(p_dbo_ef, "p_panel_dbo_ef.rds")
saveRDS(p_od_ef,  "p_panel_od_ef.rds")
saveRDS(p_tbz_ef, "p_panel_tbz_ef.rds")
saveRDS(p_m3,     "p_panel_m3.rds")
