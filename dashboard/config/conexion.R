# ------------------------------------------------------------------------------
# Cargar .env desde dashboard/ o raíz (Paginaweb) y configurar pool
# ------------------------------------------------------------------------------
FECHA_DESDE_DASHBOARD <- as.Date("2018-01-01")  # alineado a run_analisis_titulos.R

env_candidates <- c(
  file.path(getwd(), ".env"),
  file.path(getwd(), "..", ".env"),
  file.path(getwd(), "..", "..", ".env")
)
for (env_file in env_candidates) {
  if (file.exists(env_file)) {
    env_lines <- readLines(env_file, warn = FALSE)
    for (line in env_lines) {
      line <- trimws(line)
      if (!nzchar(line) || startsWith(line, "#")) next
      eq_pos <- regexpr("=", line, fixed = TRUE)
      if (eq_pos < 2L) next
      key <- substr(line, 1L, eq_pos - 1L)
      val <- substr(line, eq_pos + 1L, nchar(line))
      val <- gsub('^["\']|["\']$', "", val)
      if (key == "PGHOST")               Sys.setenv(PGHOST               = val)
      if (key == "PGPORT")               Sys.setenv(PGPORT               = val)
      if (key == "PGUSER_NOTICIAS")      Sys.setenv(PGUSER_NOTICIAS      = val)
      if (key == "PGPASSWORD_NOTICIAS")  Sys.setenv(PGPASSWORD_NOTICIAS  = val)
      if (key == "PGDATABASE_NOTICIAS")  Sys.setenv(PGDATABASE_NOTICIAS  = val)
      if (key %in% c("PGUSER_NOTICIAS_LECTURA", "PGPASSWORD_NOTICIAS_LECTURA",
                     "PGUSER_NOTICIAS_TELEMETRIA", "PGPASSWORD_NOTICIAS_TELEMETRIA",
                     "PG_STATEMENT_TIMEOUT", "PG_CONNECT_TIMEOUT",
                     "DASHBOARD_CACHE_SEGUNDOS", "DASHBOARD_REINTENTO_BASE_SEGUNDOS")) {
        do.call(Sys.setenv, setNames(list(val), key))
      }
      if (key == "PGUSER")               Sys.setenv(PGUSER               = val)
      if (key == "PGPASSWORD")           Sys.setenv(PGPASSWORD           = val)
      if (key == "PGDATABASE")           Sys.setenv(PGDATABASE           = val)
    }
    break
  }
}

pg_host     <- Sys.getenv("PGHOST", "localhost")
pg_port     <- as.integer(Sys.getenv("PGPORT", "5432"))
pg_user     <- Sys.getenv("PGUSER_NOTICIAS", Sys.getenv("PGUSER", "noticias"))
pg_password <- Sys.getenv("PGPASSWORD_NOTICIAS", Sys.getenv("PGPASSWORD", ""))
pg_db       <- Sys.getenv("PGDATABASE_NOTICIAS", Sys.getenv("PGDATABASE", "noticias_chile"))

# Roles propios (Paginaweb, migrations/noticias/0004_vistas_y_roles_dashboard.sql):
# noticias_lectura solo lee y noticias_telemetria solo inserta en
# noticias_interacciones. Si no están configurados, se usa el usuario de arriba,
# como antes, para que el dashboard no se caiga mientras se activan.
pg_user_lectura         <- Sys.getenv("PGUSER_NOTICIAS_LECTURA", "")
pg_password_lectura     <- Sys.getenv("PGPASSWORD_NOTICIAS_LECTURA", "")
pg_user_telemetria      <- Sys.getenv("PGUSER_NOTICIAS_TELEMETRIA", "")
pg_password_telemetria  <- Sys.getenv("PGPASSWORD_NOTICIAS_TELEMETRIA", "")
# Sin usuario de telemetría propio se usa el general (PGUSER_NOTICIAS), no el
# de lectura: noticias_lectura no puede insertar en noticias_interacciones.
if (!(nzchar(pg_user_telemetria) && nzchar(pg_password_telemetria))) {
  pg_user_telemetria <- pg_user
  pg_password_telemetria <- pg_password
}
if (nzchar(pg_user_lectura) && nzchar(pg_password_lectura)) {
  pg_user <- pg_user_lectura
  pg_password <- pg_password_lectura
}

ollama_base_url <- Sys.getenv("OLLAMA_HOST", "http://localhost:11434")

# Límite por consulta (formato PostgreSQL: 30s, 1500ms, 2min). Se valida
# porque se interpola en un SET (no admite parámetros).
pg_statement_timeout <- validar_statement_timeout(Sys.getenv("PG_STATEMENT_TIMEOUT", "30s"))

# Segundos de espera para abrir una conexión: sin esto, una base caída deja
# el proceso de R (todas las sesiones) esperando el timeout de TCP.
pg_connect_timeout <- suppressWarnings(as.integer(Sys.getenv("PG_CONNECT_TIMEOUT", "10")))
if (is.na(pg_connect_timeout) || pg_connect_timeout < 1L) pg_connect_timeout <- 10L

# Caché de lecturas compartida entre sesiones (funciones/cache.R). Los datos
# se recalculan una vez al día; DASHBOARD_CACHE_SEGUNDOS=0 la desactiva.
cache_segundos <- suppressWarnings(as.numeric(Sys.getenv("DASHBOARD_CACHE_SEGUNDOS", "600")))
if (is.na(cache_segundos)) cache_segundos <- 600
CACHE_CONSULTAS <- nueva_cache_consultas(cache_segundos)

# Tope de eventos de telemetría de todas las sesiones de este proceso
# (funciones/telemetria.R); cada sesión tiene además el suyo.
LIMITE_TELEMETRIA_PROCESO <- nuevo_limitador(TELEMETRIA_MAX_PROCESO_MINUTO, 60)

# Los pools se crean la primera vez que se usan y, si la base no responde,
# se reintenta en el uso siguiente (funciones/base_datos.R): el proceso
# arranca aunque PostgreSQL esté caído y se recupera sin reiniciarlo.
PROVEEDOR_POOL <- nuevo_proveedor_pool(function() {
  if (!nzchar(pg_password)) stop("Definir PGPASSWORD para el dashboard.")
  dbPool(
    RPostgres::Postgres(),
    host = pg_host,
    port = pg_port,
    user = pg_user,
    password = pg_password,
    dbname = pg_db,
    connect_timeout = as.character(pg_connect_timeout),
    application_name = "dashboard_noticias",
    # Revisar cada 15 s las conexiones guardadas: tras un reinicio de la
    # base, las rotas se reemplazan pronto en vez de fallar hasta 60 s.
    validationInterval = 15,
    onCreate = function(con) {
      tryCatch(dbExecute(con, "SET work_mem = '64MB'"), error = function(e) NULL)
      # Cortar consultas desbocadas (p. ej. regex sobre todos los titulares)
      # para que no retengan conexiones del pool indefinidamente.
      tryCatch(dbExecute(con, paste0("SET statement_timeout = '", pg_statement_timeout, "'")),
               error = function(e) message("Aviso: no se pudo fijar statement_timeout: ", e$message))
    }
  )
  # Las vistas terminos_unificados_* las crea la migración 0004 de Paginaweb
  # (migrations/noticias/); el dashboard ya no necesita permiso de CREATE.
})
get_pool <- PROVEEDOR_POOL$obtener

# Estado de la base para todas las sesiones: con la base caída se pregunta
# como mucho una vez cada DASHBOARD_REINTENTO_BASE_SEGUNDOS (15 por defecto).
reintento_base <- suppressWarnings(as.numeric(Sys.getenv("DASHBOARD_REINTENTO_BASE_SEGUNDOS", "15")))
if (is.na(reintento_base) || reintento_base < 1) reintento_base <- 15
VIGILANTE_BASE <- nuevo_vigilante_base(function() base_responde(get_pool), intervalo = reintento_base)

# Pool aparte y chico para la telemetría: con los roles separados, la conexión
# de lectura no puede insertar y la de telemetría no puede leer.
PROVEEDOR_POOL_TELEMETRIA <- nuevo_proveedor_pool(function() {
  if (!nzchar(pg_password_telemetria)) stop("Definir PGPASSWORD para la telemetría del dashboard.")
  dbPool(
    RPostgres::Postgres(),
    host = pg_host,
    port = pg_port,
    user = pg_user_telemetria,
    password = pg_password_telemetria,
    dbname = pg_db,
    connect_timeout = as.character(pg_connect_timeout),
    application_name = "dashboard_noticias_telemetria",
    minSize = 0,
    maxSize = 2,
    onCreate = function(con) {
      # Un INSERT de telemetría nunca debe retener el proceso.
      tryCatch(dbExecute(con, "SET statement_timeout = '5s'"),
               error = function(e) message("Aviso: no se pudo fijar statement_timeout (telemetría): ", e$message))
    }
  )
})
get_pool_telemetria <- PROVEEDOR_POOL_TELEMETRIA$obtener

onStop(function() {
  if (!is.null(PROVEEDOR_POOL$actual())) poolClose(PROVEEDOR_POOL$actual())
  if (!is.null(PROVEEDOR_POOL_TELEMETRIA$actual())) poolClose(PROVEEDOR_POOL_TELEMETRIA$actual())
})
