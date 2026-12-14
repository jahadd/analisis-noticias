  # ---- UI y gráfico pestaña Medios: panel de términos ----
  output$selector_terminos_medios <- renderUI({
    disponibles <- terminos_medios_disponibles()
    anadidos    <- terminos_anadidos_por_clic_medios()
    if (length(disponibles) == 0) return(NULL)
    choices <- setNames(disponibles, disponibles)
    top <- top_10_medios()
    current <- isolate(input$terminos_medios)
    compartida <- isolate(seleccion_compartida())
    selected <- if (!is.null(compartida)) {
      intersect(compartida, disponibles)
    } else if (!is.null(current) && length(current) > 0) {
      intersect(current, disponibles)
    } else {
      if (nrow(top) >= 2) head(top$termino, 2) else if (nrow(top) == 1) top$termino else character(0)
    }
    div(class = "term-chips-box",
      tags$label(class = "control-label", style = "display: block; margin-bottom: 6px;",
        tr("media.sidebar.terms_for_chart")
      ),
      checkboxGroupInput(
        "terminos_medios",
        label = NULL,
        choices = choices,
        selected = selected,
        inline = TRUE
      )
    )
  })


  output$frecuencia_termino_medios <- renderUI({
    busq <- trimws(if (is.null(input$busqueda_termino_medios)) "" else input$busqueda_termino_medios)
    if (nchar(busq) == 0)
      return(tags$p(class = "frecuencia-termino-msg", tr("trends.term_search.hint")))
    res <- resultados_busqueda_termino_medios()
    if (is.null(res) || nrow(res) == 0)
      return(tags$p(class = "frecuencia-termino-msg", paste0(tr("trends.term_search.no_match"), " \"", busq, "\".")))
    items <- lapply(seq_len(nrow(res)), function(i) {
      # Literal JS seguro (comillas, barras, saltos de línea) vía JSON; el
      # atributo onclick lo escapa luego htmltools para HTML.
      term_js <- as.character(jsonlite::toJSON(res$termino[i], auto_unbox = TRUE))
      onclick_js <- sprintf("Shiny.setInputValue('termo_añadir_medios', %s, {priority: 'event'})", term_js)
      nombre_node <- local({
        t <- res$termino[i]
        variantes_lema <- LEMAS_INVERSO[[t]]
        if (grepl(" ", t, fixed = TRUE)) {
          parts <- strsplit(t, " ", fixed = TRUE)[[1]]
          tagList(
            tags$span(class = "frecuencia-termino-nombre", t),
            tags$span(
              style = "display: inline-flex; gap: 3px; flex-wrap: wrap; margin-left: 5px;",
              lapply(parts, function(p) tags$span(
                style = "font-size: 0.7em; background: #cfe2ff; color: #084298; border-radius: 3px; padding: 1px 5px;",
                p
              ))
            )
          )
        } else if (length(variantes_lema) > 0L) {
          tagList(
            tags$span(class = "frecuencia-termino-nombre", t),
            tags$span(
              style = "display: inline-flex; gap: 3px; flex-wrap: wrap; margin-left: 5px;",
              lapply(variantes_lema, function(v) tags$span(
                style = "font-size: 0.7em; background: #d1e7dd; color: #0a3622; border-radius: 3px; padding: 1px 5px;",
                v
              ))
            )
          )
        } else {
          tags$span(class = "frecuencia-termino-nombre", t)
        }
      })
      tags$div(
        class = "frecuencia-termino-item",
        `data-term` = res$termino[i],
        onclick = onclick_js,
        role = "button",
        nombre_node,
        tags$span(class = "frecuencia-termino-num", paste0("(", format(res$total[i], big.mark = ".", decimal.mark = ","), ")"))
      )
    })
    tags$div(
      tags$p(style = "font-size: 0.85em; color: #6c757d; margin-bottom: 4px;", paste0(tr("trends.term_search.variants_found"), " '", busq, "':")),
      tags$div(class = "frecuencia-termino-lista", items)
    )
  })

  observeEvent(input$termo_añadir_medios, {
    term <- input$termo_añadir_medios
    if (is.null(term) || !nzchar(trimws(term))) return()
    sel <- isolate(seleccion_compartida())
    if (is.null(sel)) sel <- isolate(input$terminos_medios)
    seleccion_compartida(unique(c(sel, term)))
    terminos_anadidos_por_clic_medios(unique(c(terminos_anadidos_por_clic_medios(), term)))
  })

  # Gráfico: repetición de conceptos por medio (barras agrupadas)
  output$grafico_conceptos_por_medio <- renderPlotly({
    d <- datos_conceptos_por_medio()
    if (nrow(d) == 0) {
      return(plot_ly() %>%
        add_trace(x = 0, y = 0, type = "scatter", mode = "markers",
                  marker = list(opacity = 0, size = 0.1), hoverinfo = "skip", showlegend = FALSE) %>%
        layout(
          title = list(text = tr("trends.chart.no_terms_selected"), font = list(size = 14)),
          margin = list(t = 60),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) %>% config(displayModeBar = FALSE))
    }
    terminos <- unique(d$termino)
    medios_orden <- noticias_por_medio()$medio
    paleta <- c("#0d6efd", "#e74c3c", "#2ecc71", "#f1c40f", "#9b59b6", "#1abc9c", "#e67e22", "#3498db")
    p <- plot_ly()
    for (i in seq_along(terminos)) {
      sub <- d %>% filter(termino == terminos[i]) %>% arrange(match(medio, medios_orden))
      p <- p %>% add_trace(
        data = sub,
        x = ~medio,
        y = ~n,
        type = "bar",
        name = terminos[i],
        marker = list(color = paleta[(i - 1L) %% length(paleta) + 1L]),
        hovertemplate = paste0("%{x}<br>", terminos[i], ": %{y:.0f}<extra></extra>")
      )
    }
    metrica_label <- tr("media.chart.metric_label")
    p <- p %>% layout(
      barmode = "group",
      xaxis = list(title = tr("media.chart.axis.outlet"), tickangle = -45, categoryorder = "array", categoryarray = medios_orden),
      yaxis = list(title = metrica_label, zeroline = FALSE),
      legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                    bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                    title = list(text = tr("media.chart.legend.concept")), font = list(size = 10, family = "Arial, sans-serif"),
                    tracegroupgap = 0),
      margin = list(b = 80, t = 30, l = 60, r = 30)
    )
    p %>% descargable(tr("media.tab.concepts.chart1.title"), volumen()$total)
  })

  # ---- Diagnóstico de captura por medio (para colorear el gráfico de volumen) ----
  # Problemas conocidos que no se pueden inferir de los datos (curado a mano).
  problemas_medios_fijos <- function() c(
    izquierdadiario = tr("media.diag.scraper_broken"),
    redgol = tr("media.diag.discontinued")
  )
  DIAG_UMBRAL_GAP_DIAS <- 30L

  diagnostico_medios <- reactive({
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    q <- "
      WITH fechas_medio AS (
        SELECT DISTINCT fuente, fecha FROM noticias WHERE fecha BETWEEN $1 AND $2
      ), gaps AS (
        SELECT fuente, fecha, LAG(fecha) OVER (PARTITION BY fuente ORDER BY fecha) AS prev
        FROM fechas_medio
      ), max_gaps AS (
        SELECT DISTINCT ON (fuente) fuente,
               (fecha - prev - 1)::int AS gap_dias,
               (prev + 1)::text  AS gap_desde,
               (fecha - 1)::text AS gap_hasta
        FROM gaps WHERE prev IS NOT NULL
        ORDER BY fuente, (fecha - prev) DESC
      ), ultimos AS (
        SELECT fuente, MAX(fecha) AS ultima FROM fechas_medio GROUP BY fuente
      )
      SELECT u.fuente, COALESCE(m.gap_dias, 0) AS gap_dias,
             m.gap_desde, m.gap_hasta, u.ultima::text AS ultima
      FROM ultimos u LEFT JOIN max_gaps m USING (fuente)
    "
    d <- tryCatch(dbGetQuery(pool, q, params = list(start, f$end)),
                  error = function(e) data.frame())
    if (nrow(d) == 0) return(d)
    d$dias_inactivo <- as.integer(f$end - as.Date(d$ultima))
    d$estado <- "ok"
    d$problema <- ""
    con_gap <- d$gap_dias >= DIAG_UMBRAL_GAP_DIAS
    d$estado[con_gap] <- "gap"
    d$problema[con_gap] <- sprintf(
      tr("media.diag.gap"),
      format(as.Date(d$gap_desde[con_gap]), "%d-%m-%Y"),
      format(as.Date(d$gap_hasta[con_gap]), "%d-%m-%Y"),
      d$gap_dias[con_gap])
    inactivo <- d$dias_inactivo >= DIAG_UMBRAL_GAP_DIAS
    d$estado[inactivo] <- "malo"
    d$problema[inactivo] <- sprintf(
      tr("media.diag.inactive"),
      format(as.Date(d$ultima[inactivo]), "%d-%m-%Y"))
    problemas_fijos <- problemas_medios_fijos()
    fijo <- d$fuente %in% names(problemas_fijos)
    d$estado[fijo] <- "malo"
    d$problema[fijo] <- paste0("⛔ ", problemas_fijos[d$fuente[fijo]])
    d
  })

  # Gráfico: distribución por medio (pestaña Medios)
  output$grafico_por_medio <- renderPlotly({
    d <- noticias_por_medio()
    if (nrow(d) == 0) {
      return(plot_ly() %>%
        add_trace(x = 0, y = 0, type = "scatter", mode = "markers",
                  marker = list(opacity = 0, size = 0.1), hoverinfo = "skip", showlegend = FALSE) %>%
        layout(
          title = list(text = tr("trends.top_terms_chart.no_data"), font = list(size = 14)),
          margin = list(t = 60),
          xaxis = list(showticklabels = FALSE, zeroline = FALSE),
          yaxis = list(showticklabels = FALSE, zeroline = FALSE)
        ) %>% config(displayModeBar = FALSE))
    }
    d <- d[order(d$total), ]
    diag <- diagnostico_medios()
    d$estado <- "ok"
    d$problema <- ""
    if (nrow(diag) > 0) {
      idx <- match(d$medio, diag$fuente)
      hay <- !is.na(idx)
      d$estado[hay] <- diag$estado[idx[hay]]
      d$problema[hay] <- diag$problema[idx[hay]]
    }
    colores <- colorRampPalette(c("#6c9bd1", "#0d6efd"))(nrow(d))
    colores[d$estado == "gap"]  <- "#f59e0b"
    colores[d$estado == "malo"] <- "#dc2626"
    plot_ly(
      x = d$total,
      y = factor(d$medio, levels = d$medio),
      customdata = ifelse(nzchar(d$problema), paste0("<br>", d$problema), ""),
      type = "bar", orientation = "h",
      marker = list(
        color = colores,
        line = list(color = "rgba(255,255,255,0)", width = 0)
      ),
      hovertemplate = paste0("<b>%{y}</b><br>", tr("media.chart.hover.news"), "%{x:,.0f}%{customdata}<extra></extra>")
    ) %>%
    layout(
      xaxis = list(title = tr("media.chart.axis.news_count"), zeroline = FALSE, showgrid = TRUE, gridcolor = "#eee"),
      yaxis = list(title = NULL, tickfont = list(size = 11)),
      margin = list(l = 130, r = 30, t = 20, b = 50),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "#ffffff"
    ) %>%
    descargable(tr("media.tab.volume.chart1.title"), volumen()$total)
  })

  # ---- Términos más repetidos por medio (gráfico de barras) ----
  selected_medio_terminos <- reactiveVal(NULL)

  observeEvent(noticias_por_medio(), {
    medios <- noticias_por_medio()$medio
    if (length(medios) == 0) return()
    actual <- selected_medio_terminos()
    if (is.null(actual) || !actual %in% medios)
      selected_medio_terminos(medios[1])
  }, priority = 10)

  observeEvent(input$medio_terminos_seleccionado, {
    if (is.null(input$medio_terminos_seleccionado) || !nzchar(trimws(input$medio_terminos_seleccionado))) return()
    selected_medio_terminos(input$medio_terminos_seleccionado)
  })

  output$selector_medio_terminos <- renderUI({
    medios <- noticias_por_medio()$medio
    if (length(medios) == 0) return(tags$p(class = "small-metric", tr("media.selector.no_outlets")))
    sel <- selected_medio_terminos()
    if (is.null(sel)) sel <- medios[1]
    selectInput("medio_terminos_seleccionado", label = NULL, choices = medios, selected = sel)
  })

  # Actualizar selector de fuente para la red de co-ocurrencia y evolución por concepto
  observe({
    medios <- noticias_por_medio()$medio
    if (length(medios) == 0L) return()
    updateSelectInput(session, "fuente_red", choices = medios, selected = medios[1L])
    updateSelectInput(session, "medio_evolucion_concepto", choices = medios, selected = medios[1L])
  })
