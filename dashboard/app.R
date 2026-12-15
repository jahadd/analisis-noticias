# Dashboard de noticias — etiquetas en titulares
# Requiere: shiny, plotly, pool, DBI, RPostgres, ggplot2, dplyr
# Variables: PGHOST, PGPORT, PGUSER_NOTICIAS/PGPASSWORD_NOTICIAS/PGDATABASE_NOTICIAS (o PGUSER/...)
# Roles propios (recomendado): PGUSER_NOTICIAS_LECTURA/PGPASSWORD_NOTICIAS_LECTURA y
# PGUSER_NOTICIAS_TELEMETRIA/PGPASSWORD_NOTICIAS_TELEMETRIA.
# Lee .env en dashboard/ o en raíz del proyecto (Paginaweb). Datos desde 2018; tabla noticias usa columna fuente (medio).

suppressPackageStartupMessages({
  library(shiny)
  library(plotly)
  library(pool)
  library(DBI)
  library(RPostgres)
  library(ggplot2)
  library(dplyr)
  if (requireNamespace("igraph", quietly = TRUE)) library(igraph)
  if (requireNamespace("httr2", quietly = TRUE)) library(httr2)
})

# No enviar al navegador el texto de errores internos (SQL, rutas, etc.):
# Shiny muestra un mensaje genérico y el detalle queda en el log del servidor.
options(shiny.sanitize.errors = TRUE)

# Funciones puras (sin estado), con pruebas en tests/testthat/.
source("funciones/sql.R", local = TRUE, encoding = "UTF-8")
source("funciones/cache.R", local = TRUE, encoding = "UTF-8")
source("funciones/telemetria.R", local = TRUE, encoding = "UTF-8")
source("funciones/formato.R", local = TRUE, encoding = "UTF-8")
source("funciones/base_datos.R", local = TRUE, encoding = "UTF-8")

source("config/conexion.R", local = TRUE, encoding = "UTF-8")

source("i18n.R")
source("terminos_alias.R")
# Stopwords centralizadas (fuente única: stopwords.R en la raíz del proyecto;
# en la imagen Docker queda en /srv/stopwords.R, también un nivel arriba).
source("../stopwords.R")

source("ui/recursos.R", local = TRUE, encoding = "UTF-8")
source("ui/ui.R", local = TRUE, encoding = "UTF-8")

# ------------------------------------------------------------------------------
# Server
# ------------------------------------------------------------------------------
server <- function(input, output, session) {
  source("servidor/01_estado.R", local = TRUE, encoding = "UTF-8")

  source("servidor/02_tendencias_datos.R", local = TRUE, encoding = "UTF-8")

  source("servidor/03_descarga.R", local = TRUE, encoding = "UTF-8")

  source("servidor/04_noticias_volumen.R", local = TRUE, encoding = "UTF-8")

  source("servidor/05_medios_datos.R", local = TRUE, encoding = "UTF-8")

  source("servidor/06_mas_info.R", local = TRUE, encoding = "UTF-8")

  source("servidor/07_tendencias_salidas.R", local = TRUE, encoding = "UTF-8")

  source("servidor/08_medios_salidas.R", local = TRUE, encoding = "UTF-8")

  source("servidor/09_red.R", local = TRUE, encoding = "UTF-8")

  source("servidor/10_sentimiento.R", local = TRUE, encoding = "UTF-8")

  source("servidor/11_medios_terminos.R", local = TRUE, encoding = "UTF-8")
}

# ------------------------------------------------------------------------------
# Lanzar app (desde R o RStudio, o: Rscript -e "shiny::runApp('dashboard', port=3838)")
# Desde la carpeta noticias: runApp("dashboard", port = 3838)
# Si no se actualizan gráficos o selectores: reiniciar la app (Ctrl+C y volver a runApp)
# y/o vaciar caché del navegador (Ctrl+Shift+R o Cmd+Shift+R para recarga forzada).
# ------------------------------------------------------------------------------
shinyApp(ui = ui, server = server)
