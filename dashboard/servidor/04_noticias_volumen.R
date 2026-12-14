  # Volumen (total noticias, promedio). Valores numéricos para evitar integer64.
  volumen <- reactive({
    f <- fechas()
    q <- "
      SELECT COALESCE(SUM(total_noticias), 0) AS total,
             COALESCE(COUNT(*), 0) AS dias
      FROM metricas_titulos_diarias
      WHERE fecha >= $1 AND fecha <= $2
    "
    r <- dbGetQuery(pool, q, params = list(f$start, f$end))
    total <- as.numeric(as.integer(r$total))
    dias <- as.numeric(as.integer(r$dias))
    list(total = total, dias = dias, promedio = if (dias > 0) round(total / dias, 1) else 0)
  })

  # Fechas para la tabla de noticias: igual al rango global
  fechas_noticias <- reactive({ fechas() })

  # Dirección de orden para la columna Fecha
  orden_fecha <- reactiveVal("DESC")

  # IDs semánticos para la tabla de noticias.
  # VSS desactivado: la búsqueda semántica solo devuelve artículos indexados en DuckDB.
  # Como el store puede estar desactualizado (Shiny mantiene un lock de lectura que
  # bloquea run_embeddings.R), los artículos recientes quedan invisibles. Además, la
  # búsqueda por embedding no garantiza coincidencia con la palabra exacta del titular.
  # El path de regex en PostgreSQL (título ~* \y<término>\y) cubre todos los artículos
  # en tiempo real y es el correcto para búsqueda por palabra clave.
  ids_semanticos_tabla <- reactive({ NULL })

  # Total de noticias en el rango (desde 2018; con filtro de búsqueda en titulares y medio)
  total_noticias_rango <- reactive({
    f <- fechas_noticias()
    start <- f$start
    busq <- trimws(if (is.null(busqueda_titulo_debounced())) "" else busqueda_titulo_debounced())
    medio <- if (is.null(input$filtro_medio_noticias) || input$filtro_medio_noticias == "todos") NULL else input$filtro_medio_noticias

    ids_sem <- ids_semanticos_tabla()
    if (!is.null(ids_sem)) {
      if (length(ids_sem) == 0L) return(0L)
      # DBI/RPostgres no bindea un vector como array PG (lo trata como batch);
      # expandir a placeholders individuales, como en el resto del archivo.
      ph_ids <- paste(sprintf("$%d", seq_along(ids_sem)), collapse = ", ")
      filtro_medio_sql <- if (!is.null(medio)) paste0(" AND fuente = $", length(ids_sem) + 1L) else ""
      q <- paste0("SELECT COUNT(*) AS n FROM noticias WHERE id = ANY(ARRAY[", ph_ids, "]::text[])", filtro_medio_sql)
      params <- as.list(ids_sem)
      if (!is.null(medio)) params <- c(params, list(medio))
      out <- dbGetQuery(pool, q, params = params)
      return(as.integer(as.numeric(out$n)))
    }

    filtro_medio_sql <- if (!is.null(medio)) " AND fuente = $3" else ""
    filtro_busq_sql  <- if (nchar(busq) > 0L) paste0(" AND titulo ~* $", if (!is.null(medio)) 4L else 3L) else ""
    q <- paste0("SELECT COUNT(*) AS n FROM noticias WHERE fecha >= $1 AND fecha <= $2", filtro_medio_sql, filtro_busq_sql)
    params <- list(start, f$end)
    if (!is.null(medio)) params <- c(params, list(medio))
    if (nchar(busq) > 0L) {
      busq_esc <- gsub("([.+*?\\[\\](){}|^$\\\\])", "\\\\\\1", busq, perl = TRUE)
      params <- c(params, list(paste0("\\y", busq_esc, "\\y")))
    }
    out <- dbGetQuery(pool, q, params = params)
    as.integer(as.numeric(out$n))
  })

  page_noticias <- reactiveVal(1L)
  observeEvent(fechas(), { page_noticias(1L) })
  observeEvent(busqueda_titulo_debounced(), { page_noticias(1L) }, ignoreInit = TRUE)
  observeEvent(input$filtro_medio_noticias, { page_noticias(1L) }, ignoreInit = TRUE)

  observe({
    medios <- sort(noticias_por_medio()$medio)
    updateSelectInput(session, "filtro_medio_noticias",
      choices = setNames(c("todos", medios), c(tr("filter.all_media"), medios)),
      selected = "todos")
  })
  observeEvent(input$toggle_fecha_orden, {
    orden_fecha(if (orden_fecha() == "DESC") "ASC" else "DESC")
    page_noticias(1L)
  }, ignoreInit = TRUE)

  # Tabla últimas noticias (5 por página; desde 2018; cada noticia con su medio/fuente)
  tabla_noticias <- reactive({
    f <- fechas_noticias()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    pg <- max(1L, as.integer(page_noticias()))
    dir <- if (orden_fecha() == "ASC") "ASC" else "DESC"
    busq <- trimws(if (is.null(busqueda_titulo_debounced())) "" else busqueda_titulo_debounced())
    medio <- if (is.null(input$filtro_medio_noticias) || input$filtro_medio_noticias == "todos") NULL else input$filtro_medio_noticias

    ids_sem <- ids_semanticos_tabla()
    if (!is.null(ids_sem)) {
      if (length(ids_sem) == 0L) return(data.frame(titulo = character(), fecha = character(), medio = character(), url = character()))
      # DBI/RPostgres no bindea un vector como array PG (lo trata como batch);
      # expandir a placeholders individuales, como en el resto del archivo.
      ph_ids <- paste(sprintf("$%d", seq_along(ids_sem)), collapse = ", ")
      n_ids <- length(ids_sem)
      filtro_medio_sql <- if (!is.null(medio)) paste0(" AND fuente = $", n_ids + 1L) else ""
      idx_offset <- n_ids + if (!is.null(medio)) 2L else 1L
      q <- paste0(
        "SELECT titulo, fecha, fuente AS medio, url FROM noticias",
        " WHERE id = ANY(ARRAY[", ph_ids, "]::text[])", filtro_medio_sql,
        " ORDER BY fecha ", dir,
        " LIMIT 5 OFFSET $", idx_offset
      )
      params <- as.list(ids_sem)
      if (!is.null(medio)) params <- c(params, list(medio))
      params <- c(params, list((pg - 1L) * 5L))
      return(dbGetQuery(pool, q, params = params))
    }

    # Construir cláusulas dinámicamente
    filtro_medio_sql <- if (!is.null(medio)) " AND fuente = $3" else ""
    idx_busq <- if (!is.null(medio)) 4L else 3L
    filtro_busq_sql  <- if (nchar(busq) > 0L) paste0(" AND titulo ~* $", idx_busq) else ""
    idx_offset <- idx_busq + if (nchar(busq) > 0L) 1L else 0L
    q <- paste0(
      "SELECT titulo, fecha, fuente AS medio, url FROM noticias",
      " WHERE fecha >= $1 AND fecha <= $2",
      filtro_medio_sql, filtro_busq_sql,
      " ORDER BY fecha ", dir,
      " LIMIT 5 OFFSET $", idx_offset
    )
    params <- list(start, f$end)
    if (!is.null(medio)) params <- c(params, list(medio))
    if (nchar(busq) > 0L) {
      busq_esc <- gsub("([.+*?\\[\\](){}|^$\\\\])", "\\\\\\1", busq, perl = TRUE)
      params <- c(params, list(paste0("\\y", busq_esc, "\\y")))
    }
    params <- c(params, list((pg - 1L) * 5L))
    dbGetQuery(pool, q, params = params)
  })

  # Serie temporal: noticias por día (para pestaña Volumen)
  volumen_por_dia <- reactive({
    f <- fechas()
    q <- "
      SELECT fecha, total_noticias
      FROM metricas_titulos_diarias
      WHERE fecha >= $1 AND fecha <= $2
      ORDER BY fecha
    "
    out <- dbGetQuery(pool, q, params = list(f$start, f$end))
    if (nrow(out) > 0L) out$total_noticias <- as.integer(as.numeric(out$total_noticias))
    out
  })

  # Evolución de volumen por medio en el tiempo (pestaña Volumen de datos)
  volumen_por_medio_tiempo <- reactive({
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    if (f$por_ano) {
      q <- "
        SELECT EXTRACT(YEAR FROM fecha)::int AS periodo, fuente AS medio, COUNT(*) AS total
        FROM noticias
        WHERE fecha >= $1 AND fecha <= $2
        GROUP BY periodo, fuente
        ORDER BY periodo, fuente
      "
    } else {
      q <- paste0("
        SELECT DATE_TRUNC('", gran_tiempo(f), "', fecha)::date AS periodo, fuente AS medio, COUNT(*) AS total
        FROM noticias
        WHERE fecha >= $1 AND fecha <= $2
        GROUP BY periodo, fuente
        ORDER BY periodo, fuente
      ")
    }
    tryCatch({
      r <- dbGetQuery(pool, q, params = list(start, f$end))
      if (nrow(r) == 0) return(r)
      r$total <- as.integer(as.numeric(r$total))
      r
    }, error = function(e) data.frame(periodo = character(), medio = character(), total = integer()))
  })

  output$selector_medios_evol_volumen <- renderUI({
    d <- volumen_por_medio_tiempo()
    if (nrow(d) == 0) return(NULL)
    todos <- d %>% group_by(medio) %>% summarise(total = sum(total), .groups = "drop") %>%
      arrange(desc(total)) %>% pull(medio)
    top3 <- head(todos, 3L)
    current <- isolate(input$medios_evol_volumen_sel)
    sel <- if (!is.null(current) && length(current) > 0) intersect(current, todos) else top3
    if (length(sel) == 0) sel <- top3
    div(class = "term-chips-box", style = "margin-bottom: 0.75rem;",
      checkboxGroupInput(
        "medios_evol_volumen_sel",
        label = NULL,
        choices = setNames(todos, todos),
        selected = sel,
        inline = TRUE
      )
    )
  })

  output$grafico_evolucion_volumen_por_medio <- renderPlotly({
    d <- volumen_por_medio_tiempo()
    if (nrow(d) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(text = tr("trends.top_terms_chart.no_data"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 14)) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    sel_medios <- input$medios_evol_volumen_sel
    if (!is.null(sel_medios) && length(sel_medios) > 0) d <- d[d$medio %in% sel_medios, ]
    if (nrow(d) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(text = tr("media.volume_evol.select_outlet"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 13, color = "#6c757d")) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    por_ano <- fechas()$por_ano
    medios <- unique(d$medio)
    paleta <- colorRampPalette(c(
      "#0d6efd","#e74c3c","#2ecc71","#f1c40f","#9b59b6",
      "#1abc9c","#e67e22","#3498db","#e91e63","#00bcd4",
      "#8bc34a","#ff5722","#795548","#607d8b","#673ab7"
    ))(max(length(medios), 1L))
    p <- plot_ly()
    if (por_ano) {
      for (i in seq_along(medios)) {
        sub <- d %>% filter(medio == medios[i]) %>% arrange(periodo)
        p <- p %>% add_trace(
          x = sub$periodo, y = sub$total, type = "scatter", mode = "lines",
          name = medios[i],
          fill = "tozeroy",
          fillcolor = paste0(paleta[i], "30"),
          line = list(width = 2, color = paleta[i]),
          hovertemplate = paste0(tr("trends.chart.hover.year"), "%{x}<br>", tr("media.chart.hover.news"), "%{y:,.0f}<br>", tr("media.chart.hover.outlet"), medios[i], "<extra></extra>")
        )
      }
      p <- p %>% layout(
        xaxis = list(title = tr("trends.chart.axis.year"), tickvals = sort(unique(d$periodo)), zeroline = FALSE, showgrid = TRUE),
        yaxis = list(title = tr("media.chart.axis.news_published"), zeroline = FALSE, showgrid = TRUE),
        legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                      bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                      font = list(size = 10, family = "Arial, sans-serif"), tracegroupgap = 0),
        margin = list(b = 50, t = 30, l = 60, r = 30),
        plot_bgcolor = "#ffffff", paper_bgcolor = "#ffffff"
      )
    } else {
      d$periodo <- as.Date(d$periodo)
      rango <- range(d$periodo)
      dias_rango <- as.numeric(difftime(rango[2], rango[1], units = "days"))
      diario <- gran_tiempo(fechas()) == "day"
      # Eje X adaptado al rango, con el mismo criterio que el gráfico de volumen general
      if (!diario) {
        breaks_x <- seq(rango[1], rango[2], by = "1 month")
        tick_fmt <- "%b %Y"
      } else if (dias_rango <= 7) {
        breaks_x <- seq(rango[1], rango[2], by = "1 day")
        tick_fmt <- "%d %b"
      } else if (dias_rango <= 31) {
        breaks_x <- seq(rango[1], rango[2], by = "2 days")
        tick_fmt <- "%d %b"
      } else {
        breaks_x <- seq(rango[1], rango[2], by = "1 week")
        tick_fmt <- "%d %b"
      }
      tickvals_ms <- as.numeric(as.POSIXct(breaks_x, tz = "UTC")) * 1000
      hover_x <- if (diario) paste0(tr("trends.chart.hover.date"), "%{x|%d %b %Y}") else paste0(tr("media.chart.hover.month"), "%{x|%b %Y}")
      for (i in seq_along(medios)) {
        sub <- d %>% filter(medio == medios[i]) %>% arrange(periodo)
        p <- p %>% add_trace(
          x = sub$periodo, y = sub$total, type = "scatter", mode = "lines+markers",
          name = medios[i],
          fill = "tozeroy",
          fillcolor = paste0(paleta[i], "30"),
          line = list(width = 2, color = paleta[i]),
          hovertemplate = paste0(hover_x, "<br>", tr("media.chart.hover.news"), "%{y:,.0f}<br>", tr("media.chart.hover.outlet"), medios[i], "<extra></extra>")
        )
      }
      p <- p %>% layout(
        xaxis = list(type = "date", title = list(text = if (diario) tr("trends.chart.axis.date") else tr("media.chart.axis.month"), standoff = 12),
          tickmode = "array", tickvals = tickvals_ms, ticktext = format(breaks_x, tick_fmt),
          tickangle = -45, tickfont = list(size = 10),
          zeroline = FALSE, showgrid = TRUE),
        yaxis = list(title = tr("media.chart.axis.news_published"), zeroline = FALSE, showgrid = TRUE),
        legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                      bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                      font = list(size = 10, family = "Arial, sans-serif"), tracegroupgap = 0),
        margin = list(b = 50, t = 30, l = 60, r = 30),
        plot_bgcolor = "#ffffff", paper_bgcolor = "#ffffff"
      )
    }
    p %>% descargable(tr("media.tab.volume.chart2.title"), volumen()$total)
  })

  # Distribución por medio (pestaña Medios; columna fuente = medio, desde 2018)
  noticias_por_medio <- reactive({
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    q <- "
      SELECT fuente AS medio, COUNT(*) AS total
      FROM noticias
      WHERE fecha >= $1 AND fecha <= $2
      GROUP BY fuente
      ORDER BY total DESC
    "
    out <- dbGetQuery(pool, q, params = list(start, f$end))
    if (nrow(out) > 0L) out$total <- as.numeric(as.integer(out$total))
    out
  })
