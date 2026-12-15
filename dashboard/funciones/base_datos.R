# Base de datos caída: aviso en vez de error, y vuelta sola cuando responde.
#
# Sin esto, si PostgreSQL no respondía, la sesión se caía al arrancar
# (pantalla gris de Shiny) o cada gráfico mostraba el error rojo genérico.
# Ahora:
#   * el pool se crea la primera vez que se usa y, si falla, se reintenta en
#     el pedido siguiente (nuevo_proveedor_pool), así el proceso no queda
#     atascado sin pool;
#   * una consulta que falla porque la base no responde termina en silencio
#     (como req()) y la sesión muestra aviso_base_caida() arriba;
#   * un vigilante por proceso vuelve a preguntar a la base cada `intervalo`
#     segundos; cuando responde, las salidas se recalculan solas.
# Un error que no es de conexión (SQL, statement_timeout) se propaga igual
# que antes.

# Guarda el objeto que devuelve crear() (el pool). Si crear() falla no se
# guarda nada y el próximo obtener() vuelve a intentarlo.
nuevo_proveedor_pool <- function(crear) {
  estado <- new.env(parent = emptyenv())
  estado$objeto <- NULL
  list(
    obtener = function() {
      if (is.null(estado$objeto)) estado$objeto <- crear()
      estado$objeto
    },
    actual = function() estado$objeto
  )
}

# TRUE si la base contesta un SELECT 1 por la conexión (o pool) que entrega
# obtener(); FALSE si obtener() o la consulta fallan.
base_responde <- function(obtener, consultar = function(con, sql) DBI::dbGetQuery(con, sql)) {
  tryCatch({
    # obtener() se llama aparte: R evalúa los argumentos solo si se usan, y
    # un consultar() que no mire la conexión no debe saltarse el intento.
    con <- obtener()
    consultar(con, "SELECT 1")
    TRUE
  }, error = function(e) FALSE)
}

# Estado de la base compartido por todas las sesiones del proceso.
# comprobar() pregunta con responde() si pasaron `intervalo` segundos desde
# la última pregunta (o si forzar = TRUE); si no, repite la última respuesta.
# Así, con la base caída, el proceso pregunta como mucho una vez por
# intervalo aunque haya muchas sesiones abiertas. Devuelve TRUE si responde.
nuevo_vigilante_base <- function(responde, intervalo = 15,
                                 reloj = function() as.numeric(Sys.time())) {
  estado <- new.env(parent = emptyenv())
  estado$caida <- FALSE
  estado$ultima <- -Inf
  comprobar <- function(forzar = FALSE) {
    if (forzar || reloj() - estado$ultima >= intervalo) {
      estado$ultima <- reloj()
      caida <- !isTRUE(tryCatch(responde(), error = function(e) FALSE))
      if (caida != estado$caida) {
        message(if (caida) "[base] la base de datos no responde; se muestra el aviso"
                else "[base] la base de datos volvió a responder")
      }
      estado$caida <- caida
    }
    !estado$caida
  }
  list(comprobar = comprobar, caida = function() estado$caida, intervalo = intervalo)
}

# Corre ejecutar(). Si falla y la base no responde, llama a al_caer() y
# termina con el mismo error silencioso de req(FALSE): la salida queda en
# blanco, sin el error rojo. Si la base responde, el error se propaga.
consulta_protegida <- function(ejecutar, vigilante, al_caer) {
  tryCatch(ejecutar(), error = function(e) {
    if (inherits(e, "shiny.silent.error")) stop(e)
    # Si ya se sabe que está caída, no se vuelve a preguntar antes del
    # intervalo; si se creía arriba, se confirma ahora.
    if (vigilante$comprobar(forzar = !vigilante$caida())) stop(e)
    message("[base] error de conexión: ", conditionMessage(e))
    al_caer()
    shiny::req(FALSE)
  })
}

# Aviso que se muestra arriba del dashboard mientras la base no responde.
# tr(clave) traduce con el idioma de la sesión (i18n.R).
aviso_base_caida <- function(tr) {
  htmltools::div(
    class = "aviso-base", role = "alert",
    htmltools::tags$strong(tr("db.unavailable.title")), " ",
    htmltools::tags$span(tr("db.unavailable.body"))
  )
}
