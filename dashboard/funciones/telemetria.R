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
# NULL o vacío se guarda como NA; varios valores se unen con ", ".
telemetria_valor <- function(valor, max_caracteres = TELEMETRIA_MAX_VALOR) {
  if (is.null(valor) || length(valor) == 0L) return(NA_character_)
  texto <- paste(as.character(unlist(valor, use.names = FALSE)), collapse = ", ")
  if (is.na(texto)) return(NA_character_)
  substr(enc2utf8(texto), 1L, max_caracteres)
}

# Devuelve una función sin argumentos que responde TRUE si todavía cabe un
# evento (y lo cuenta) o FALSE si se pasó del tope. `reloj` se puede
# reemplazar en las pruebas.
nuevo_limitador <- function(max_por_ventana, ventana_segundos = 60,
                            max_total = Inf,
                            reloj = function() as.numeric(Sys.time())) {
  marcas <- numeric(0)
  total <- 0
  function() {
    ahora <- reloj()
    marcas <<- marcas[marcas > ahora - ventana_segundos]
    if (total >= max_total || length(marcas) >= max_por_ventana) return(FALSE)
    marcas <<- c(marcas, ahora)
    total <<- total + 1
    TRUE
  }
}
