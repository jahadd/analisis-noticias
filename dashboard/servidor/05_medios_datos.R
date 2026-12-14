  # ---- Pestaña Medios: conceptos por medio ----
  # Las palabras buscadas quedan disponibles en ambos paneles.
  terminos_anadidos_por_clic_medios <- terminos_anadidos_por_clic

  # Top 10 términos para el selector de Medios (misma lógica que Tendencias)
  top_10_medios <- reactive({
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

  terminos_medios_disponibles <- reactive({
    top <- top_10_medios()
    anadidos <- terminos_anadidos_por_clic_medios()
    if (nrow(top) == 0 && length(anadidos) == 0) return(character(0))
    base <- if (nrow(top) > 0) top$termino else character(0)
    unique(c(base, anadidos))
  })

  # Búsqueda de términos para añadir al gráfico Medios
  resultados_busqueda_termino_medios <- reactive({
    busq <- trimws(if (is.null(input$busqueda_termino_medios)) "" else input$busqueda_termino_medios)
    if (nchar(busq) == 0) return(NULL)
    f <- fechas()
    cfg <- tabla_config()
    patron <- paste0(gsub("_", "\\\\_", gsub("%", "\\\\%", gsub("\\\\", "\\\\\\\\", busq, fixed = TRUE), fixed = TRUE), fixed = TRUE), "%")
    q <- paste0("
      SELECT ", cfg$col_t, " AS termino, SUM(", cfg$col_f, ") AS total
      FROM ", cfg$tabla, "
      WHERE fecha >= $1 AND fecha <= $2 AND ", cfg$col_t, " ILIKE $3", cfg$filtro_tipo, "
      GROUP BY termino
      ORDER BY
        CASE WHEN LOWER(", cfg$col_t, ") = LOWER($4) THEN 0 ELSE 1 END,
        total DESC
      LIMIT 20
    ")
    out <- dbGetQuery(pool, q, params = list(f$start, f$end, patron, busq))
    if (nrow(out) == 0) return(out)
    out$total <- as.integer(as.numeric(out$total))
    if (requireNamespace("SnowballC", quietly = TRUE) && nrow(out) > 1) {
      stem_t <- function(t) {
        words <- strsplit(tolower(t), " ", fixed = TRUE)[[1]]
        paste(SnowballC::wordStem(words, language = "es"), collapse = " ")
      }
      out$stem_key <- vapply(out$termino, stem_t, character(1L))
      out <- out[!duplicated(out$stem_key), , drop = FALSE]
      out$stem_key <- NULL
    }
    head(out, 6L)
  })

  # Por cada término seleccionado: sumar frecuencias por medio desde la tabla precalculada.
  datos_conceptos_por_medio <- reactive({
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    cfg <- tabla_config()
    terms <- input$terminos_medios
    if (is.null(terms) || length(terms) == 0L) {
      top <- top_10_medios()
      if (nrow(top) == 0) return(data.frame(medio = character(), termino = character(), n = integer()))
      terms <- head(top$termino, 2)
    }
    medios <- noticias_por_medio()$medio
    if (length(medios) == 0L) return(data.frame(medio = character(), termino = character(), n = integer()))

    if (!cfg$tiene_pm) return(data.frame(medio = character(), termino = character(), n = integer()))

    # VSS no se usa aquí: ragnar_retrieve_vss devuelve los K más similares
    # semánticamente, no todos los artículos que contienen el término; el conteo
    # por medio queda sesgado a las fuentes mejor representadas en el top-K (mismo
    # problema que ya se corrigió en datos_evolucion). La tabla precalculada da
    # conteos exactos por keyword para todos los medios.
    out_list <- vector("list", length(terms))
    for (i in seq_along(terms)) {
      q <- paste0("
        SELECT fuente AS medio, SUM(", cfg$col_f_pm, ") AS n
        FROM ", cfg$tabla_pm, "
        WHERE fecha >= $1 AND fecha <= $2 AND lower(", cfg$col_t_pm, ") = lower($3)", cfg$filtro_tipo_pm, "
        GROUP BY fuente
      ")
      r <- tryCatch(
        dbGetQuery(pool, q, params = list(start, f$end, terms[i])),
        error = function(e) data.frame(medio = character(), n = integer())
      )
      r$n <- as.integer(as.numeric(r$n))
      r$termino <- rep(terms[i], nrow(r))
      grid <- expand.grid(medio = medios, termino = terms[i], stringsAsFactors = FALSE)
      r <- left_join(grid, r, by = c("medio", "termino")) %>% mutate(n = coalesce(n, 0L))
      out_list[[i]] <- r
    }
    bind_rows(out_list)
  })
