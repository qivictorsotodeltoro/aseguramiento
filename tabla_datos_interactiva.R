
# ============================================================
# Producción de tabla interactiva DT
# Congelamiento para uso en R Markdown
# ============================================================

# ---- Locale -----------------------------------------------
Sys.setlocale("LC_CTYPE", "Spanish_Mexico.utf8")

# ---- Librerías ---------------------------------------------
library(readxl)
library(DT)
library(htmltools)

# ---- Configuración DT --------------------------------------
options(DT.fillContainer = FALSE)

# ---- Datos -------------------------------------------------
archivo <- file.choose()
datos <- read_xlsx(archivo)

# ---- Incluir m3 simulados ----------------------------------

set.seed(123)

m3 <- cumsum(rnorm(144, mean = 0, sd = 1.5)) + 60
m3 <- round(m3, 2)

datos$m3 <- m3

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
dt <- datatable(
  datos,
  options = list(
    pageLength = 12,
    autoWidth = TRUE,
    scrollY = NULL,
    dom = "ltip" 
  ),
  class = "stripe hover compact",
  width = "100%"
)

# ---- Wrapper final (CRÍTICO) -------------------------------
dt_widget <- tagList(dt_css, dt)

# ---- Visualización local (opcional) ------------------------
browsable(dt_widget)

# ---- Congelamiento -----------------------------------------
saveRDS(
  dt_widget,
  file = "tabla_datos_interactiva.rds"
)


