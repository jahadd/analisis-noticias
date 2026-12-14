  # Términos distintos en el período (entero para evitar integer64). Excluye stopwords como en el análisis.
  n_terminos <- reactive({
    f <- fechas()
    cfg <- tabla_config()
    sw <- all_stopwords()
    ph_dyn <- paste(sprintf("$%d", seq(3L, length.out = length(sw))), collapse = ", ")
    q <- paste0("SELECT COUNT(DISTINCT ", cfg$col_t, ") AS n FROM ", cfg$tabla, " WHERE fecha >= $1 AND fecha <= $2 AND ", cfg$col_t, " NOT IN (", ph_dyn, ")", cfg$filtro_tipo)
    out <- dbGetQuery(pool, q, params = c(list(f$start, f$end), as.list(sw)))
    as.integer(as.numeric(out$n))
  })

  # Término más frecuente (nombre + frecuencia). total como entero. Excluye stopwords.
  termino_top <- reactive({
    f <- fechas()
    cfg <- tabla_config()
    sw <- all_stopwords()
    ph_dyn <- paste(sprintf("$%d", seq(3L, length.out = length(sw))), collapse = ", ")
    q <- paste0("
      SELECT ", cfg$col_t, " AS termino, SUM(", cfg$col_f, ") AS total
      FROM ", cfg$tabla, "
      WHERE fecha >= $1 AND fecha <= $2 AND ", cfg$col_t, " NOT IN (", ph_dyn, ")", cfg$filtro_tipo, "
      GROUP BY termino
      ORDER BY total DESC
      LIMIT 1
    ")
    out <- dbGetQuery(pool, q, params = c(list(f$start, f$end), as.list(sw)))
    if (nrow(out) > 0L) out$total <- as.integer(as.numeric(out$total))
    out
  })

  # Top 10 términos para el selector y gráfico de evolución (elegir 1 a 10). total como entero. Excluye stopwords.
  top_10_evol <- reactive({
    f <- fechas()
    cfg <- tabla_config()
    sw <- all_stopwords()
    ph_dyn <- paste(sprintf("$%d", seq(3L, length.out = length(sw))), collapse = ", ")
    q <- paste0("
      SELECT ", cfg$col_t, " AS termino, SUM(", cfg$col_f, ") AS total
      FROM ", cfg$tabla, "
      WHERE fecha >= $1 AND fecha <= $2 AND ", cfg$col_t, " NOT IN (", ph_dyn, ")", cfg$filtro_tipo, "
      GROUP BY termino
      ORDER BY total DESC
      LIMIT 10
    ")
    out <- dbGetQuery(pool, q, params = c(list(f$start, f$end), as.list(sw)))
    if (nrow(out) > 0L) out$total <- as.integer(as.numeric(out$total))
    out
  })

  # La selección solo cambia ante un clic real en las casillas o en un resultado
  # de búsqueda. NULL significa que todavía no hubo elección y permite mostrar
  # el top-2 inicial; character(0) significa que se desmarcaron todas.
  seleccion_compartida <- reactiveVal(NULL)
  terminos_anadidos_por_clic <- reactiveVal(character(0))
  observeEvent(input$terminos_compartidos_usuario, {
    sel <- as.character(unlist(input$terminos_compartidos_usuario$selected, use.names = FALSE))
    seleccion_compartida(sel)
    # Guardar también los términos que llegaron desde la otra pestaña. Quitar
    # la marca no los elimina de la lista de casillas.
    terminos_anadidos_por_clic(unique(c(terminos_anadidos_por_clic(), sel)))
  })
  sincronizar_seleccion <- function() {
    sel <- isolate(seleccion_compartida())
    if (is.null(sel)) return()
    hacia <- function(id, disponibles, actual) {
      objetivo <- intersect(sel, disponibles)
      if (!setequal(objetivo, actual))
        updateCheckboxGroupInput(session, id, selected = objetivo)
    }
    hacia("terminos_evolucion", isolate(terminos_evolucion_disponibles()), isolate(input$terminos_evolucion))
    hacia("terminos_medios", isolate(terminos_medios_disponibles()), isolate(input$terminos_medios))
  }
  observeEvent(seleccion_compartida(), sincronizar_seleccion(), ignoreNULL = TRUE)
  observeEvent(input$tabs, sincronizar_seleccion(), ignoreInit = TRUE)

  # Términos disponibles: top 10 y palabras guardadas desde cualquiera de las pestañas.
  terminos_evolucion_disponibles <- reactive({
    top <- top_10_evol()
    anadidos <- terminos_anadidos_por_clic()
    if (nrow(top) == 0 && length(anadidos) == 0) return(character(0))
    base <- if (nrow(top) > 0) top$termino else character(0)
    unique(c(base, anadidos))
  })

  # Top 30 términos para el gráfico de barras. total como numérico para evitar integer64 en plotly. Excluye stopwords.
  top_30_df <- reactive({
    f <- fechas()
    cfg <- tabla_config()
    sw <- all_stopwords()
    ph_dyn <- paste(sprintf("$%d", seq(3L, length.out = length(sw))), collapse = ", ")
    q <- paste0("
      SELECT ", cfg$col_t, " AS termino, SUM(", cfg$col_f, ") AS total
      FROM ", cfg$tabla, "
      WHERE fecha >= $1 AND fecha <= $2 AND ", cfg$col_t, " NOT IN (", ph_dyn, ")", cfg$filtro_tipo, "
      GROUP BY termino
      ORDER BY total DESC
      LIMIT 30
    ")
    out <- dbGetQuery(pool, q, params = c(list(f$start, f$end), as.list(sw)))
    if (nrow(out) > 0L) out$total <- as.numeric(as.integer(out$total))
    out
  })

  # Datos de evolución para términos seleccionados (frecuencia como entero para evitar integer64 en plotly)
  datos_evolucion <- reactive({
    f <- fechas()
    cfg <- tabla_config()
    terms <- input$terminos_evolucion
    if (is.null(terms) || length(terms) == 0L)
      return(data.frame(fecha = as.Date(character()), termino = character(), frecuencia = integer()))

    # Frecuencia literal de cada término por día (una línea por concepto).
    # Nota: NO se usa búsqueda semántica aquí. Con top_k alto, ragnar_retrieve_vss
    # devolvía casi todos los documentos para cualquier término, por lo que todas
    # las líneas quedaban idénticas (superpuestas) y el gráfico mostraba "un solo
    # concepto". La tabla precalculada de frecuencias da una serie distinta por
    # palabra, que es exactamente "cómo evolucionó su presencia en los titulares".
    ph <- paste(sprintf("$%d", seq(3L, length.out = length(terms))), collapse = ", ")
    q <- paste0("
      SELECT fecha, ", cfg$col_t, " AS termino, ", cfg$col_f, " AS frecuencia
      FROM ", cfg$tabla, "
      WHERE fecha >= $1 AND fecha <= $2 AND ", cfg$col_t, " IN (", ph, ")", cfg$filtro_tipo, "
      ORDER BY fecha
    ")
    params <- c(list(f$start, f$end), as.list(terms))
    out <- dbGetQuery(pool, q, params = params)
    out$fecha <- as.Date(out$fecha)
    out$frecuencia <- as.integer(as.numeric(out$frecuencia))
    out
  })
