  # Términos más repetidos por medio: lee de la tabla precalculada, excluyendo stopwords
  terminos_por_medio_df <- reactive({
    req(selected_medio_terminos())
    cfg <- tabla_config()
    if (!cfg$tiene_pm) return(data.frame(termino = character(), freq = integer()))
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    sw <- all_stopwords()
    ph_dyn <- paste(sprintf("$%d", seq(4L, length.out = length(sw))), collapse = ", ")
    q <- paste0("
      SELECT ", cfg$col_t_pm, " AS termino, SUM(", cfg$col_f_pm, ") AS freq
      FROM ", cfg$tabla_pm, "
      WHERE fecha >= $1 AND fecha <= $2 AND fuente = $3 AND ", cfg$col_t_pm, " NOT IN (", ph_dyn, ")", cfg$filtro_tipo_pm, "
      GROUP BY termino
      ORDER BY freq DESC
      LIMIT 25
    ")
    r <- tryCatch(
      dbGetQuery(pool, q, params = c(list(start, f$end, selected_medio_terminos()), as.list(sw))),
      error = function(e) data.frame(termino = character(), freq = integer())
    )
    if (is.null(r) || nrow(r) == 0) return(data.frame(termino = character(), freq = integer()))
    r$freq <- as.integer(as.numeric(r$freq))
    r
  })

  # Evolución temporal de los top términos del medio seleccionado
  evolucion_terminos_por_medio <- reactive({
    req(selected_medio_terminos())
    cfg <- tabla_config()
    if (!cfg$tiene_pm) return(data.frame(fecha = as.Date(character()), termino = character(), frecuencia = integer()))
    top <- terminos_por_medio_df()
    if (nrow(top) == 0) return(data.frame(fecha = as.Date(character()), termino = character(), frecuencia = integer()))
    terms <- head(top$termino, 30L)
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    ph <- paste(sprintf("$%d", seq(4L, length.out = length(terms))), collapse = ", ")
    q <- paste0("
      SELECT fecha, ", cfg$col_t_pm, " AS termino, SUM(", cfg$col_f_pm, ") AS frecuencia
      FROM ", cfg$tabla_pm, "
      WHERE fecha >= $1 AND fecha <= $2 AND fuente = $3 AND ", cfg$col_t_pm, " IN (", ph, ")", cfg$filtro_tipo_pm, "
      GROUP BY fecha, termino
      ORDER BY fecha
    ")
    tryCatch(
      {
        r <- dbGetQuery(pool, q, params = c(list(start, f$end, selected_medio_terminos()), as.list(terms)))
        r$fecha <- as.Date(r$fecha)
        r$frecuencia <- as.integer(as.numeric(r$frecuencia))
        r
      },
      error = function(e) data.frame(fecha = as.Date(character()), termino = character(), frecuencia = integer())
    )
  })

  evolucion_concepto_por_medio <- reactive({
    cfg <- tabla_config()
    if (!cfg$tiene_pm) return(data.frame(fecha = as.Date(character()), termino = character(), frecuencia = integer()))
    terms <- input$terminos_medios
    if (is.null(terms) || length(terms) == 0)
      return(data.frame(fecha = as.Date(character()), termino = character(), frecuencia = integer()))
    medio_sel <- trimws(if (is.null(input$medio_evolucion_concepto)) "" else input$medio_evolucion_concepto)
    req(nchar(medio_sel) > 0)
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    ph <- paste(sprintf("lower($%d)", seq(4L, length.out = length(terms))), collapse = ", ")
    q <- paste0("
      SELECT fecha, ", cfg$col_t_pm, " AS termino, SUM(", cfg$col_f_pm, ") AS frecuencia
      FROM ", cfg$tabla_pm, "
      WHERE fecha >= $1 AND fecha <= $2 AND fuente = $3 AND lower(", cfg$col_t_pm, ") IN (", ph, ")", cfg$filtro_tipo_pm, "
      GROUP BY fecha, termino
      ORDER BY fecha, termino
    ")
    tryCatch({
      r <- dbGetQuery(pool, q, params = c(list(start, f$end, medio_sel), as.list(terms)))
      if (nrow(r) == 0) return(r)
      r$fecha <- as.Date(r$fecha)
      r$frecuencia <- as.integer(as.numeric(r$frecuencia))
      r
    }, error = function(e) data.frame(fecha = as.Date(character()), termino = character(), frecuencia = integer()))
  })

  output$grafico_evolucion_concepto_por_medio <- renderPlotly({
    terms <- input$terminos_medios
    medio_sel <- trimws(if (is.null(input$medio_evolucion_concepto)) "" else input$medio_evolucion_concepto)
    if (is.null(terms) || length(terms) == 0 || nchar(medio_sel) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(text = tr("media.concept_evol.select_hint"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 13, color = "#6c757d")) %>%
        layout(xaxis = list(showticklabels = FALSE, zeroline = FALSE),
               yaxis = list(showticklabels = FALSE, zeroline = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    d <- evolucion_concepto_por_medio()
    if (nrow(d) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(text = paste0(tr("media.concept_evol.no_data_prefix"), " \"", medio_sel, "\" ", tr("media.concept_evol.no_data_suffix")),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 13)) %>%
        layout(xaxis = list(showticklabels = FALSE, zeroline = FALSE),
               yaxis = list(showticklabels = FALSE, zeroline = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    d <- mutate(d, fecha = as.Date(fecha), frecuencia = as.numeric(frecuencia))
    por_ano <- fechas()$por_ano
    terminos_grafico <- unique(d$termino)
    paleta <- c("#0d6efd", "#e74c3c", "#2ecc71", "#f1c40f", "#9b59b6", "#1abc9c", "#e67e22", "#3498db")
    if (por_ano) {
      d <- d %>% mutate(ano = as.integer(format(fecha, "%Y"))) %>%
        group_by(ano, termino) %>% summarise(frecuencia = sum(frecuencia), .groups = "drop")
      p <- plot_ly()
      for (i in seq_along(terminos_grafico)) {
        sub <- d %>% filter(termino == terminos_grafico[i]) %>% arrange(ano)
        p <- p %>% add_trace(
          x = sub$ano, y = sub$frecuencia, type = "scatter", mode = "lines+markers",
          name = terminos_grafico[i],
          line = list(width = 1.5, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          marker = list(size = 6, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          hovertemplate = paste0(tr("trends.chart.hover.year"), "%{x}<br>", tr("trends.chart.hover.frequency"), "%{y:.0f}<br>", tr("trends.chart.hover.term"), terminos_grafico[i], "<extra></extra>")
        )
      }
      p <- p %>% layout(
        title = list(text = paste0(tr("media.concept_evol.title_prefix"), " \"", medio_sel, "\""), font = list(size = 13), x = 0.5, xanchor = "center"),
        xaxis = list(title = tr("trends.chart.axis.year"), tickvals = sort(unique(d$ano)), zeroline = FALSE, showgrid = TRUE),
        yaxis = list(title = tr("trends.chart.axis.frequency"), zeroline = FALSE, showgrid = TRUE),
        legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                      bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                      font = list(size = 10, family = "Arial, sans-serif"), tracegroupgap = 0),
        margin = list(b = 50, t = 50, l = 60, r = 30),
        plot_bgcolor = "#ffffff", paper_bgcolor = "#ffffff"
      )
    } else {
      rango <- range(d$fecha)
      dias_rango <- as.numeric(difftime(rango[2], rango[1], units = "days"))
      breaks_x <- if (dias_rango <= 7) seq(rango[1], rango[2], by = "1 day") else
                  if (dias_rango <= 31) seq(rango[1], rango[2], by = "2 days") else
                  seq(rango[1], rango[2], by = "1 month")
      tick_fmt <- if (dias_rango <= 31) "%d %b" else "%b %Y"
      tickvals_ms <- as.numeric(as.POSIXct(breaks_x, tz = "UTC")) * 1000
      p <- plot_ly()
      for (i in seq_along(terminos_grafico)) {
        sub <- d %>% filter(termino == terminos_grafico[i]) %>% arrange(fecha)
        p <- p %>% add_trace(
          x = sub$fecha, y = sub$frecuencia, type = "scatter", mode = "lines+markers",
          name = terminos_grafico[i],
          line = list(width = 1.5, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          marker = list(size = 5, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          hovertemplate = paste0(tr("trends.chart.hover.date"), "%{x|%d/%m/%Y}<br>", tr("trends.chart.hover.frequency"), "%{y:.0f}<br>", tr("trends.chart.hover.term"), terminos_grafico[i], "<extra></extra>")
        )
      }
      p <- p %>% layout(
        title = list(text = paste0(tr("media.concept_evol.title_prefix"), " \"", medio_sel, "\""), font = list(size = 13), x = 0.5, xanchor = "center"),
        xaxis = list(type = "date", title = list(text = tr("trends.chart.axis.date"), standoff = 12),
          tickmode = "array", tickvals = tickvals_ms, ticktext = format(breaks_x, tick_fmt),
          tickangle = if (dias_rango <= 31) -25 else -45, tickfont = list(size = 11),
          zeroline = FALSE, showgrid = TRUE),
        yaxis = list(title = tr("trends.chart.axis.frequency"), zeroline = FALSE, showgrid = TRUE),
        legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                      bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                      font = list(size = 10, family = "Arial, sans-serif"), tracegroupgap = 0),
        margin = list(b = 60, t = 50, l = 60, r = 30),
        plot_bgcolor = "#ffffff", paper_bgcolor = "#ffffff"
      )
    }
    p %>% descargable(tr("media.tab.concepts.chart2.title"), volumen()$total)
  })

  output$grafico_terminos_por_medio <- renderPlotly({
    d <- terminos_por_medio_df()
    if (nrow(d) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(
          text = tr("media.terms_by_outlet.no_data"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 14)
        ) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    d <- head(d[order(d$freq, decreasing = TRUE), ], 15L)
    colores_pie <- c("#a8c8e8","#f4a9a8","#a8d8a8","#f9e4a8","#c8b4e8",
                     "#a8e0d4","#f4c88c","#a8c4e0","#f4b8d0","#a8dce8",
                     "#c8e0a8","#f4c4a8","#c4b8b0","#b8c8d4","#c4b8e0")
    plot_ly(
      labels = d$termino,
      values = d$freq,
      type = "pie",
      textposition = "inside",
      textinfo = "label+percent",
      insidetextorientation = "radial",
      hovertemplate = paste0("<b>%{label}</b><br>", tr("trends.chart.hover.frequency"), "%{value:,.0f}<br>%{percent}<extra></extra>"),
      marker = list(
        colors = colores_pie[seq_len(nrow(d))],
        line = list(color = "#ffffff", width = 1.5)
      ),
      showlegend = FALSE
    ) %>%
    layout(
      title = list(
        text = paste0(tr("media.terms_by_outlet.pie_title_prefix"), " ", selected_medio_terminos()),
        font = list(size = 13), x = 0.5, xanchor = "center"
      ),
      margin = list(l = 20, r = 20, t = 50, b = 20),
      paper_bgcolor = "#ffffff"
    ) %>%
    descargable(tr("media.tab.top_terms.chart1.title"), volumen()$total)
  })

  output$selector_evol_terminos_medio <- renderUI({
    top <- terminos_por_medio_df()
    if (nrow(top) == 0) return(NULL)
    terminos <- head(top$termino, 30L)
    current <- isolate(input$terminos_evol_medio_sel)
    sel <- if (!is.null(current) && length(current) > 0) intersect(current, terminos) else head(terminos, 5L)
    if (length(sel) == 0) sel <- head(terminos, 5L)
    div(class = "term-chips-box", style = "margin-bottom: 0.75rem;",
      checkboxGroupInput(
        "terminos_evol_medio_sel",
        label = NULL,
        choices = setNames(terminos, terminos),
        selected = sel,
        inline = TRUE
      )
    )
  })

  output$grafico_evolucion_terminos_por_medio <- renderPlotly({
    d <- evolucion_terminos_por_medio()
    if (nrow(d) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(
          text = tr("media.terms_by_outlet.no_data"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 14)
        ) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    sel_terms <- input$terminos_evol_medio_sel
    if (!is.null(sel_terms) && length(sel_terms) > 0) d <- d[d$termino %in% sel_terms, ]
    if (nrow(d) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(
          text = tr("media.terms_by_outlet.select_hint"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 13, color = "#6c757d")
        ) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    d <- mutate(d, fecha = as.Date(fecha), frecuencia = as.numeric(frecuencia))
    por_ano <- fechas()$por_ano
    paleta <- c("#0d6efd", "#e74c3c", "#2ecc71", "#f1c40f", "#9b59b6", "#1abc9c", "#e67e22", "#3498db")
    if (por_ano) {
      d <- d %>% mutate(ano = as.integer(format(fecha, "%Y"))) %>%
        group_by(ano, termino) %>% summarise(frecuencia = sum(frecuencia), .groups = "drop")
      terminos <- unique(d$termino)
      p <- plot_ly()
      for (i in seq_along(terminos)) {
        sub <- d %>% filter(termino == terminos[i]) %>% arrange(ano)
        p <- p %>% add_trace(
          x = sub$ano, y = sub$frecuencia,
          type = "scatter", mode = "lines+markers", name = terminos[i],
          line = list(width = 1.5, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          marker = list(size = 6, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          hovertemplate = paste0(tr("trends.chart.hover.year"), "%{x}<br>", tr("trends.chart.hover.frequency"), "%{y:.0f}<br>", tr("trends.chart.hover.term"), terminos[i], "<extra></extra>")
        )
      }
      anos <- sort(unique(d$ano))
      p <- p %>% layout(
        xaxis = list(title = tr("trends.chart.axis.year"), tickvals = anos, zeroline = FALSE, showgrid = TRUE),
        yaxis = list(title = tr("trends.chart.axis.frequency"), zeroline = FALSE, showgrid = TRUE),
        legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                      bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                      font = list(size = 10, family = "Arial, sans-serif"), tracegroupgap = 0),
        margin = list(b = 50, t = 30, l = 60, r = 30)
      )
    } else {
      rango <- range(d$fecha)
      dias_rango <- as.numeric(difftime(rango[2], rango[1], units = "days"))
      breaks_x <- if (dias_rango <= 7) seq(rango[1], rango[2], by = "1 day") else if (dias_rango <= 31) seq(rango[1], rango[2], by = "2 days") else seq(rango[1], rango[2], by = "1 month")
      tick_fmt <- if (dias_rango <= 31) "%d %b" else "%b %Y"
      terminos <- unique(d$termino)
      p <- plot_ly()
      for (i in seq_along(terminos)) {
        sub <- d %>% filter(termino == terminos[i]) %>% arrange(fecha)
        p <- p %>% add_trace(
          x = sub$fecha, y = sub$frecuencia,
          type = "scatter", mode = "lines+markers", name = terminos[i],
          line = list(width = 1.5, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          marker = list(size = 5, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          hovertemplate = paste0(tr("trends.chart.hover.date"), "%{x|%d/%m/%Y}<br>", tr("trends.chart.hover.frequency"), "%{y:.0f}<br>", tr("trends.chart.hover.term"), terminos[i], "<extra></extra>")
        )
      }
      tickvals_ms <- as.numeric(as.POSIXct(breaks_x, tz = "UTC")) * 1000
      p <- p %>% layout(
        xaxis = list(
          type = "date", title = list(text = tr("trends.chart.axis.date"), standoff = 12),
          tickmode = "array", tickvals = tickvals_ms, ticktext = format(breaks_x, tick_fmt),
          tickangle = if (dias_rango <= 31) -25 else -45, tickfont = list(size = 11),
          zeroline = FALSE, showgrid = TRUE
        ),
        yaxis = list(title = tr("trends.chart.axis.frequency"), zeroline = FALSE, showgrid = TRUE),
        legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                      bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                      font = list(size = 10, family = "Arial, sans-serif"), tracegroupgap = 0),
        margin = list(b = 60, t = 30, l = 60, r = 30)
      )
    }
    p %>% descargable(tr("media.tab.top_terms.chart2.title"), volumen()$total)
  })

  # Los gráficos de Medios se calculan al abrir su pestaña. Precalcularlos
  # cuando están ocultos bloquea los filtros de Sentimiento y Tendencias.
