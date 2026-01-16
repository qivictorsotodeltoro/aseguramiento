# ============================================================
# Producción de tablas Monte Carlo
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

# ---- SST afluente ------------------------------------------

sst.af.mes1 <- as.numeric(as.data.frame(na.omit(datos[1:24,    8]))[,1])
sst.af.mes2 <- as.numeric(as.data.frame(na.omit(datos[25:48,   8]))[,1])
sst.af.mes3 <- as.numeric(as.data.frame(na.omit(datos[49:72,   8]))[,1])
sst.af.mes4 <- as.numeric(as.data.frame(na.omit(datos[73:96,   8]))[,1])
sst.af.mes5 <- as.numeric(as.data.frame(na.omit(datos[97:120,  8]))[,1])
sst.af.mes6 <- as.numeric(as.data.frame(na.omit(datos[121:144, 8]))[,1])

# ---- Caudal ------------------------------------------------
m3.mes1 <- as.numeric(as.data.frame(na.omit(datos[1:24,    12]))[,1])
m3.mes2 <- as.numeric(as.data.frame(na.omit(datos[25:48,   12]))[,1])
m3.mes3 <- as.numeric(as.data.frame(na.omit(datos[49:72,   12]))[,1])
m3.mes4 <- as.numeric(as.data.frame(na.omit(datos[73:96,   12]))[,1])
m3.mes5 <- as.numeric(as.data.frame(na.omit(datos[97:120,  12]))[,1])
m3.mes6 <- as.numeric(as.data.frame(na.omit(datos[121:144, 12]))[,1])


# ------------------------------------------------------------
# 5. Función para generar vectores Monte Carlo
# ------------------------------------------------------------

library(boot)   # Para bootstrap y BCa

# Función que recibe un vector y devuelve 10,000 iteraciones bootstrap de la mediana
bootstrap_MC <- function(x, n_iter = 10000, seed = 123) {
  set.seed(seed)
  
  # Estadístico: mediana
  mediana_stat <- function(data, indices) {
    sampled_data <- data[indices]
    return(median(sampled_data))
  }
  
  # Bootstrap
  boot_obj <- boot(
    data = x,
    statistic = mediana_stat,
    R = n_iter
  )
  
  # Retornamos vector de iteraciones
  return(boot_obj$t[,1])
}

# ------------------------------------------------------------
# 6. Lista de vectores
# ------------------------------------------------------------

sst.meses <- list(
  sst.af.mes1, sst.af.mes2, sst.af.mes3,
  sst.af.mes4, sst.af.mes5, sst.af.mes6
)

m3.meses <- list(
  m3.mes1, m3.mes2, m3.mes3,
  m3.mes4, m3.mes5, m3.mes6
)

# Nombres de columnas
names_sst <- paste0("SST_m", 1:6)
names_m3  <- paste0("M3_m", 1:6)

# ------------------------------------------------------------
# 7. Generar iteraciones Monte Carlo para cada vector
# ------------------------------------------------------------

# SST
mc_sst <- lapply(sst.meses, bootstrap_MC, n_iter = 10000)

# m3
mc_m3 <- lapply(m3.meses, bootstrap_MC, n_iter = 10000)

# ------------------------------------------------------------
# 8. Construir data frame final
# ------------------------------------------------------------

df_mc <- data.frame(
  mc_sst[[1]], mc_sst[[2]], mc_sst[[3]],
  mc_sst[[4]], mc_sst[[5]], mc_sst[[6]],
  mc_m3[[1]], mc_m3[[2]], mc_m3[[3]],
  mc_m3[[4]], mc_m3[[5]], mc_m3[[6]]
)

# ------------------------------------------------------------
# 8.1 Redondear valores a 2 decimales
# ------------------------------------------------------------
df_mc <- round(df_mc, 2)

# Asignar nombres a columnas
colnames(df_mc) <- c(names_sst, names_m3)

# Revisar dimensiones
dim(df_mc)    # Debe dar 10000 x 12

# Primeras filas para inspección rápida
head(df_mc)






# ============================================================
# 9. DT interactiva para tabla Monte Carlo
# ============================================================

library(DT)
library(htmltools)

# ---- Estilo corporativo -----------------------------------
verde <- "#265129"

dt_css <- tags$style(sprintf("
  body {
    font-family: system-ui, -apple-system, BlinkMacSystemFont,
                 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
  }

  table.dataTable {
    width: 100%% !important;
    font-size: 14px;
  }

  table.dataTable thead th {
    background-color: %s;
    color: white;
    font-weight: 600;
  }

  table.dataTable tbody tr:hover {
    background-color: #f0f5f0;
  }

  div.dataTables_filter label,
  div.dataTables_length label {
    font-weight: 500;
  }
", verde))

# ---- Objeto DT ---------------------------------------------
dt_mc <- datatable(
  df_mc,                  # Usamos el df_mc ya generado
  options = list(
    pageLength = 12,      # Solo mostramos 12 filas
    autoWidth = TRUE,
    scrollY = NULL,
    dom = "ltip",          # Sin búsqueda ni botones extra
    ordering = FALSE
  ),
  class = "stripe hover compact",
  width = "70%"
)

# ---- Wrapper final ----------------------------------------
dt_mc_widget <- tagList(dt_css, dt_mc)

# ---- Visualización local (opcional) ----------------------
browsable(dt_mc_widget)

# ---- Congelamiento para R Markdown / Quarto ----------------
saveRDS(
  dt_mc_widget,
  file = "tabla_mc_basica.rds"
)




# ============================================================
# DT interactiva para tabla Monte Carlo (colores corregidos)
# ============================================================

library(DT)
library(htmltools)

# ---- Colores y estilo --------------------------------------
verde <- "#265129"

sst_color <- "rgba(255, 165, 0, 0.15)"  # naranja suave/transparente
m3_color  <- "rgba(0, 123, 255, 0.12)"  # azul suave/transparente
border_color <- "rgba(0,0,0,0.05)"       # borde muy sutil

dt_css <- tags$style(sprintf("
  body {
    font-family: system-ui, -apple-system, BlinkMacSystemFont,
                 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
  }

  table.dataTable {
    width: 100%% !important;
    font-size: 14px;
    border-collapse: separate !important;
    border-spacing: 0 2px;
  }

  table.dataTable thead th {
    background-color: %s;
    color: white;
    font-weight: 600;
    text-align: center;
  }

  table.dataTable tbody tr:hover {
    background-color: #f0f5f0;
  }

  div.dataTables_filter label,
  div.dataTables_length label {
    font-weight: 500;
  }

  /* Columnas SST: 2 a 7 */
  table.dataTable td:nth-child(n+2):nth-child(-n+7) {
    background: linear-gradient(to bottom, %s 0%%, rgba(255,165,0,0.05) 100%%);
    border-bottom: 1px solid %s;
  }

  /* Columnas m3: 8 a 13 */
  table.dataTable td:nth-child(n+8):nth-child(-n+13) {
    background: linear-gradient(to bottom, %s 0%%, rgba(0,123,255,0.05) 100%%);
    border-bottom: 1px solid %s;
  }
", verde, sst_color, border_color, m3_color, border_color))

# ---- Objeto DT ---------------------------------------------
dt_mc <- datatable(
  df_mc,
  options = list(
    pageLength = 12,
    autoWidth = TRUE,
    scrollY = NULL,
    dom = "ltip",
    ordering = FALSE
  ),
  class = "stripe hover compact",
  width = "70%"
)

# ---- Wrapper final ----------------------------------------
dt_mc_widget <- tagList(dt_css, dt_mc)

# ---- Visualización local (opcional) ----------------------
browsable(dt_mc_widget)

# ---- Congelamiento para R Markdown / Quarto ----------------
saveRDS(
  dt_mc_widget,
  file = "tabla_mc_basica.rds"
)








# ------------------------------------------------------------
# 10. Inicializar listas para almacenar resultados de masas
# ------------------------------------------------------------
masa_meses <- list()

# ------------------------------------------------------------
# Producto correcto con factor 1000 L/m3
# ------------------------------------------------------------
for(i in 1:6) {
  sst_vec <- df_mc[[i]]          # mg/L
  m3_vec  <- df_mc[[i + 6]]      # m3
  
  # Masa en mg
  masa_vec <- sst_vec * m3_vec * 1000
  
  masa_meses[[i]] <- masa_vec
}

# ------------------------------------------------------------
# 10.3. Construir data frame final de masas
# ------------------------------------------------------------

df_masa <- data.frame(
  masa_meses[[1]], masa_meses[[2]], masa_meses[[3]],
  masa_meses[[4]], masa_meses[[5]], masa_meses[[6]]
)


# Las unidades están expresadas en mg/día. Convertir a kg/día.

df_masa <- df_masa * (1/1000) * (1/1000)  # ( 1 kg / 1000 g ) * ( 1000 g / 1000 mg)

# Nombres de columnas
colnames(df_masa) <- paste0("Masa/día_mes", 1:6)

# ------------------------------------------------------------
# 10.4. Redondear a 2 decimales para visualización
# ------------------------------------------------------------

df_masa <- round(df_masa, 2)

# ------------------------------------------------------------
# 10.5. Inspección rápida
# ------------------------------------------------------------
dim(df_masa)    # Debe dar 10000 x 6
head(df_masa)
summary(df_masa)



# ============================================================
# DT interactiva para tabla de masas Monte Carlo
# ============================================================

library(DT)
library(htmltools)

# ---- Colores y estilo --------------------------------------
verde <- "#265129"

masa_color   <- "rgba(0, 150, 136, 0.15)"  # azul verdoso suave
border_color <- "rgba(0,0,0,0.05)"         # borde muy sutil

dt_css <- tags$style(sprintf("
  body {
    font-family: system-ui, -apple-system, BlinkMacSystemFont,
                 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
  }

  table.dataTable {
    width: 100%% !important;
    font-size: 14px;
    border-collapse: separate !important;
    border-spacing: 0 2px;
  }

  table.dataTable thead th {
    background-color: %s;
    color: white;
    font-weight: 600;
    text-align: center;
  }

  table.dataTable tbody tr:hover {
    background-color: #f0f5f0;
  }

  div.dataTables_filter label,
  div.dataTables_length label {
    font-weight: 500;
  }

  /* Columnas de masa (todas) */
  table.dataTable td {
    background: linear-gradient(
      to bottom,
      %s 0%%,
      rgba(0,150,136,0.05) 100%%
    );
    border-bottom: 1px solid %s;
    text-align: right;
  }
", verde, masa_color, border_color))

# ---- Objeto DT ---------------------------------------------
dt_masa <- datatable(
  df_masa,
  options = list(
    pageLength = 12,
    autoWidth  = TRUE,
    scrollY   = NULL,
    dom       = "ltip",
    ordering  = FALSE
  ),
  class = "stripe hover compact",
  width = "60%"
)

# ---- Wrapper final ----------------------------------------
dt_masa_widget <- tagList(dt_css, dt_masa)

# ---- Visualización local (opcional) ------------------------
browsable(dt_masa_widget)

# ---- Congelamiento para R Markdown / Quarto ----------------
saveRDS(
  dt_masa_widget,
  file = "tabla_masas_mc.rds"
)






# ============================================================
# Tabla resumen estadística de masas Monte Carlo
# ============================================================

df_resumen_masa <- data.frame(
  Mes = paste0("Mes ", 1:6),
  Min     = apply(df_masa, 2, min),
  Q1      = apply(df_masa, 2, quantile, probs = 0.25),
  Mediana = apply(df_masa, 2, median),
  Media   = apply(df_masa, 2, mean),
  Q3      = apply(df_masa, 2, quantile, probs = 0.75),
  Max     = apply(df_masa, 2, max)
)

# Redondeo consistente
df_resumen_masa[ , -1] <- round(df_resumen_masa[ , -1], 2)

df_resumen_masa







# ============================================================
# DT interactiva – Tabla resumen de masas Monte Carlo
# ============================================================

library(DT)
library(htmltools)

# ---- Colores corporativos ----------------------------------
verde <- "#265129"
masa_color <- "rgba(0, 150, 136, 0.12)"
border_color <- "rgba(0,0,0,0.05)"

dt_css <- tags$style(sprintf("

 body {
    font-family: system-ui, -apple-system, BlinkMacSystemFont,
                 'Segoe UI', Roboto, Helvetica, Arial, sans-serif;
  }

  table.dataTable {
    width: 100%% !important;
    font-size: 14px;
    border-collapse: separate !important;
    border-spacing: 0 2px;
  }

  table.dataTable thead th {
    background-color: %s;
    color: white;
    font-weight: 600;
    text-align: center;
  }

  table.dataTable tbody td {
    background: %s;
    border-bottom: 1px solid %s;
    text-align: right;
  }

  table.dataTable tbody td:first-child {
    text-align: center;
    font-weight: 600;
    background: rgba(38, 81, 41, 0.08);
  }
", verde, masa_color, border_color))

dt_resumen_masa <- datatable(
  df_resumen_masa,
  options = list(
    dom = "t",
    ordering = FALSE
  ),
  rownames = FALSE,
  class = "stripe hover compact",
  width = "85%"
)

dt_resumen_widget <- tagList(dt_css, dt_resumen_masa)

# Visualización local
browsable(dt_resumen_widget)


saveRDS(
  dt_resumen_widget,
  file = "tabla_resumen_masas_mc.rds"
)



# ============================================================
# Visualización Monte Carlo:
# Propagación de incertidumbre SST × Caudal → Masa (kg/día)
# Histogramas + densidades | Plotly
# ============================================================


# ------------------------------------------------------------
# 1. Colores institucionales
# ------------------------------------------------------------

verde <- "#265129"   # Color institucional
oro   <- "#E3A600"   # Naranja-amarillo oro (masa)


# ------------------------------------------------------------
# 2. Selección del mes a visualizar
#    (Ejemplo: Mes 1)
# ------------------------------------------------------------

sst_vec  <- df_mc$SST_m6
m3_vec   <- df_mc$M3_m6
masa_vec <- df_masa$`Masa/día_mes6`


# ------------------------------------------------------------
# 3. Función auxiliar:
#    Densidad con control explícito de suavizado
# ------------------------------------------------------------

dens_plot <- function(x, bw = "nrd0", adjust = 1) {
  d <- density(
    x,
    bw = bw,          # ancho de banda base
    adjust = adjust   # factor de suavizado fino
  )
  data.frame(x = d$x, y = d$y)
}


# ------------------------------------------------------------
# 4. Librería gráfica
# ------------------------------------------------------------

library(plotly)


# ------------------------------------------------------------
# 5. Histograma de MASA (kg/día)
# ------------------------------------------------------------

p_masa <- plot_ly() |>
  add_histogram(
    x = masa_vec,
    histnorm = "probability density",
    marker = list(color = oro, line = list(color = "white")),
    opacity = 0.8,
    name = "Masa"
  ) |>
  add_lines(
    data = dens_plot(masa_vec, adjust = 2),
    x = ~x, y = ~y,
    line = list(color = "#8A5A00", width = 2),
    name = "Densidad"
  ) |>
  layout(
    xaxis = list(title = "kg"),
    yaxis = list(title = "Densidad")
  )


# ------------------------------------------------------------
# 6. Histograma de SST (mg/L)
# ------------------------------------------------------------

p_sst <- plot_ly() |>
  add_histogram(
    x = sst_vec,
    histnorm = "probability density",
    marker = list(color = verde),
    opacity = 0.7,
    name = "SST"
  ) |>
  add_lines(
    data = dens_plot(sst_vec, adjust = 2.5),
    x = ~x, y = ~y,
    line = list(color = verde, width = 2),
    name = "Densidad"
  ) |>
  layout(
    xaxis = list(title = "mg/L"),
    yaxis = list(title = "Densidad")
  )


# ------------------------------------------------------------
# 7. Histograma de Caudal (m³/día)
# ------------------------------------------------------------

p_m3 <- plot_ly() |>
  add_histogram(
    x = m3_vec,
    histnorm = "probability density",
    marker = list(color = verde),
    opacity = 0.7,
    name = "Caudal"
  ) |>
  add_lines(
    data = dens_plot(m3_vec, adjust = 1.75),
    x = ~x, y = ~y,
    line = list(color = verde, width = 2),
    name = "Densidad"
  ) |>
  layout(
    xaxis = list(title = "m³"),
    yaxis = list(title = "Densidad")
  )


# ------------------------------------------------------------
# 8. Composición final:
#    Masa a la izquierda,
#    SST y Caudal a la derecha (stack vertical)
# ------------------------------------------------------------

p_triple <- subplot(
  p_masa,
  subplot(p_sst, p_m3, nrows = 2, shareX = FALSE),
  widths = c(0.45, 0.55)
) |>
  layout(
    showlegend = FALSE,
    width  = 730,
    height = 460,
    margin = list(l = 40, r = 40, t = 30, b = 40),
    
    annotations = list(
      
      # Mes
      list(
        text = "<b>Mes 6</b>",
        x = 0.01, y = 0.99,
        xref = "paper", yref = "paper",
        showarrow = FALSE,
        align = "left",
        font = list(size = 14, color = "black")
      ),
      
      # Masa
      list(
        text = "<b>Masa (kg/día)</b>",
        x = 0.15, y = 0.85,
        xref = "paper", yref = "paper",
        showarrow = FALSE,
        font = list(size = 13, color = "#8A5A00")
      ),
      
      # SST
      list(
        text = "<b>Concentración (mg/L)</b>",
        x = 0.95, y = 0.97,
        xref = "paper", yref = "paper",
        showarrow = FALSE,
        font = list(size = 13, color = verde)
      ),
      
      # Caudal
      list(
        text = "<b>Caudal (m³/día)</b>",
        x = 0.59, y = 0.4,
        xref = "paper", yref = "paper",
        showarrow = FALSE,
        font = list(size = 13, color = verde)
      )
    )
  )


# ------------------------------------------------------------
# 9. Visualización local (opcional)
# ------------------------------------------------------------

p_triple


# ------------------------------------------------------------
# 10. Congelamiento para Quarto / R Markdown
# ------------------------------------------------------------

saveRDS(
  p_triple,
  file = "panel_hist_masa_mes6.rds"
)

















paleta_6 <- c(
  "#265129",  # verde institucional
  "#E3A600",  # oro
  "#7A3E3E",  # rojo óxido
  "#3F5C6B",  # azul acero
  "#5E4B6A",  # púrpura lignito
  "#6A5A4A"   # café mineral
)


paleta_extendida <- c(
  "#265129",
  "#E3A600",
  "#7A3E3E",
  "#6B3434",
  "#3F5C6B",
  "#2F4E5A",
  "#5E4B6A",
  "#4F3F5A",
  "#6A5A4A",
  "#5C4F42"
)


