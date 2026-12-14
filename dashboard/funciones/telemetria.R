# Límites de la telemetría del dashboard (tabla noticias_interacciones).
#
# Cada evento es un INSERT síncrono: sin topes, un cliente que manda inputs
# en bucle (Shiny.setInputValue desde la consola) llenaría la tabla y
# ocuparía el proceso de R. Aquí se acota el tamaño de cada valor y la
# cantidad de eventos por sesión y por proceso. Lo que el visitante ve no
# cambia: un evento descartado solo no queda registrado.

TELEMETRIA_MAX_TIPO <- 40L            # igual que VARCHAR(40) de la columna tipo
TELEMETRIA_MAX_VALOR <- 200L          # caracteres guardados de cada valor
TELEMETRIA_MAX_SESION_MINUTO <- 30L   # eventos por sesión en 60 segundos
TELEMETRIA_MAX_SESION_TOTAL <- 500L   # eventos por sesión en total
TELEMETRIA_MAX_PROCESO_MINUTO <- 600L # eventos de todas las sesiones en 60 segundos

# Texto que se guarda para un valor de input: una sola cadena, recortada.
# NULL, vacío o NA se guarda como NA; varios valores se unen con ", ".
telemetria_valor <- function(valor, max_caracteres = TELEMETRIA_MAX_VALOR) {
  valores <- as.character(unlist(valor, use.names = FALSE))
  valores <- valores[!is.na(valores)]
  if (length(valores) == 0L) return(NA_character_)
  substr(enc2utf8(paste(valores, collapse = ", ")), 1L, max_caracteres)
}

# Devuelve una función que responde TRUE si todavía cabe un evento (y lo
# cuenta) o FALSE si se pasó del tope. Con solo_consultar = TRUE responde lo
# mismo pero no cuenta el evento. `reloj` se puede reemplazar en las pruebas.
nuevo_limitador <- function(max_por_ventana, ventana_segundos = 60,
                            max_total = Inf,
                            reloj = function() as.numeric(Sys.time())) {
  marcas <- numeric(0)
  total <- 0
  function(solo_consultar = FALSE) {
    ahora <- reloj()
    marcas <<- marcas[marcas > ahora - ventana_segundos]
    if (total >= max_total || length(marcas) >= max_por_ventana) return(FALSE)
    if (!solo_consultar) {
      marcas <<- c(marcas, ahora)
      total <<- total + 1
    }
    TRUE
  }
}

# TRUE si todos los limitadores admiten el evento; solo entonces lo cuentan
# todos. Así un evento rechazado por uno no gasta el cupo de los otros.
admitir_evento <- function(...) {
  limitadores <- list(...)
  for (limite in limitadores) {
    if (!limite(solo_consultar = TRUE)) return(FALSE)
  }
  for (limite in limitadores) limite()
  TRUE
}
