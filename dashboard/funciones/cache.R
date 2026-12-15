# Caché de lecturas a PostgreSQL compartida entre sesiones.
#
# Los datos del dashboard cambian una vez al día (cuando corre el pipeline),
# pero cada sesión repetía las mismas consultas de agregados sobre millones
# de filas. La caché guarda el resultado de cada consulta (texto SQL +
# parámetros) por un tiempo corto; un error no se guarda.

# Crea la caché. Con `segundos` <= 0 devuelve NULL, y consulta_con_cache()
# va siempre a la base.
nueva_cache_consultas <- function(segundos = 600, max_bytes = 64 * 1024^2) {
  if (!is.finite(segundos) || segundos <= 0) return(NULL)
  cachem::cache_mem(max_age = segundos, max_size = max_bytes)
}

# Clave de una consulta: hash del texto y de los parámetros (con su tipo).
clave_consulta <- function(sql, params = NULL) {
  rlang::hash(list(sql, params))
}

# Devuelve el resultado guardado, o llama a ejecutar(sql, params), lo guarda
# y lo devuelve.
consulta_con_cache <- function(cache, sql, params, ejecutar) {
  if (is.null(cache)) return(ejecutar(sql, params))
  clave <- clave_consulta(sql, params)
  guardado <- cache$get(clave)
  if (!cachem::is.key_missing(guardado)) return(guardado)
  resultado <- ejecutar(sql, params)
  cache$set(clave, resultado)
  resultado
}
