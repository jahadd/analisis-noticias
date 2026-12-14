  # ---- Outputs ----
  output$card_terminos_distintos <- renderUI({
    n <- n_terminos()
    if (is.na(n)) n <- 0
    div(class = "card-box",
        h5(tr("trends.card.unique_words")),
        div(class = "valor", format(as.integer(n), big.mark = ".", decimal.mark = ","))
    )
  })

  output$card_termino_top <- renderUI({
    tt <- termino_top()
    if (nrow(tt) == 0) {
      val <- "—"
      sub <- tr("trends.card.top_word.no_data")
    } else {
      val <- tt$termino
      sub <- paste(format(as.integer(tt$total), big.mark = ".", decimal.mark = ","), tr("trends.card.top_word.appearances"))
    }
    div(class = "card-box",
        h5(tr("trends.card.top_word")),
        div(class = "valor", val),
        p(style = "margin-bottom:0; font-size:0.9em;", sub)
    )
  })

  output$texto_volumen <- renderUI({
    v <- volumen()
    tags$span(
      tr("trends.volume.label"),
      tags$strong(format(round(v$total), big.mark = ".", decimal.mark = ",")), tr("trends.volume.suffix"),
      tr("trends.volume.avg_prefix"), tags$strong(v$promedio), tr("trends.volume.avg_suffix")
    )
  })

  output$selector_terminos_evol <- renderUI({
    disponibles <- terminos_evolucion_disponibles()
    anadidos    <- terminos_anadidos_por_clic()
    if (length(disponibles) == 0) return(NULL)
    choices <- setNames(disponibles, disponibles)
    top <- top_10_evol()
    current_input <- isolate(input$terminos_evolucion)
    compartida <- isolate(seleccion_compartida())
    selected <- if (!is.null(compartida)) {
      intersect(compartida, disponibles)
    } else if (identical(input$tabs, "sentimiento")) {
      character(0)
    } else if (!is.null(current_input) && length(current_input) > 0) {
      intersect(current_input, disponibles)
    } else {
      if (nrow(top) >= 2) head(top$termino, 2) else if (nrow(top) == 1) top$termino else character(0)
    }
    div(class = "term-chips-box",
      tags$label(class = "control-label", style = "display: block; margin-bottom: 6px;",
        tr("trends.terms_compare.label")
      ),
      checkboxGroupInput(
        "terminos_evolucion",
        label = NULL,
        choices = choices,
        selected = selected,
        inline = TRUE
      )
    )
  })

  # Desmarcar un término ya NO lo saca del panel: buscarlo cuesta, y al
  # quitarlo de la lista había que volver a buscarlo para compararlo otra vez.
  # La casilla decide si se grafica; la lista guarda lo que la persona trajo.

  # Búsqueda parcial: prefix match, exact match primero; agrupar variantes morfológicas por stemming
  resultados_busqueda_termino <- reactive({
    busq <- trimws(if (is.null(input$busqueda_termino)) "" else input$busqueda_termino)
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
    # Agrupar variantes morfológicas (plural, conjugaciones) usando stemming español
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

  output$frecuencia_termino <- renderUI({
    busq <- trimws(if (is.null(input$busqueda_termino)) "" else input$busqueda_termino)
    if (nchar(busq) == 0)
      return(tags$p(class = "frecuencia-termino-msg", tr("trends.term_search.hint")))
    res <- resultados_busqueda_termino()
    if (is.null(res) || nrow(res) == 0)
      return(tags$p(class = "frecuencia-termino-msg", paste0(tr("trends.term_search.no_match"), " \"", busq, "\".")))
    items <- lapply(seq_len(nrow(res)), function(i) {
      # Literal JS seguro (comillas, barras, saltos de línea) vía JSON; el
      # atributo onclick lo escapa luego htmltools para HTML.
      term_js <- as.character(jsonlite::toJSON(res$termino[i], auto_unbox = TRUE))
      onclick_js <- sprintf("Shiny.setInputValue('termo_añadir_evol', %s, {priority: 'event'})", term_js)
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

  # Al elegir un resultado de búsqueda, se agrega a ambos paneles y se marca.
  observeEvent(input$termo_añadir_evol, {
    term <- input$termo_añadir_evol
    if (is.null(term) || !nzchar(trimws(term))) return()
    sel <- isolate(seleccion_compartida())
    if (is.null(sel)) sel <- isolate(input$terminos_evolucion)
    seleccion_compartida(unique(c(sel, term)))
    terminos_anadidos_por_clic(unique(c(terminos_anadidos_por_clic(), term)))
  })

  output$grafico_evolucion <- renderPlotly({
    d <- datos_evolucion()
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
          type = "scatter", mode = "lines+markers",
          name = terminos[i],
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
                      title = list(text = tr("trends.chart.legend.term")), font = list(size = 10, family = "Arial, sans-serif"),
                      tracegroupgap = 0),
        margin = list(b = 50, t = 30, l = 60, r = 30)
      )
    } else {
      # Eje X adaptado al rango: ≤7 días → un tick por día; ≤31 días → cada 2 días; >31 días → mensual
      rango <- range(d$fecha)
      dias_rango <- as.numeric(difftime(rango[2], rango[1], units = "days"))
      if (dias_rango <= 7) {
        breaks_x <- seq(rango[1], rango[2], by = "1 day")
        tick_fmt <- "%d %b"
      } else if (dias_rango <= 31) {
        breaks_x <- seq(rango[1], rango[2], by = "2 days")
        tick_fmt <- "%d %b"
      } else {
        breaks_x <- seq(rango[1], rango[2], by = "1 month")
        tick_fmt <- "%b %Y"
      }
      terminos <- unique(d$termino)
      p <- plot_ly()
      for (i in seq_along(terminos)) {
        sub <- d %>% filter(termino == terminos[i]) %>% arrange(fecha)
        p <- p %>% add_trace(
          x = sub$fecha, y = sub$frecuencia,
          type = "scatter", mode = "lines+markers",
          name = terminos[i],
          line = list(width = 1.5, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          marker = list(size = 6, color = paleta[(i - 1L) %% length(paleta) + 1L]),
          hovertemplate = paste0(tr("trends.chart.hover.date"), "%{x|%d/%m/%Y}<br>", tr("trends.chart.hover.frequency"), "%{y:.0f}<br>", tr("trends.chart.hover.term"), terminos[i], "<extra></extra>")
        )
      }
      tickvals_ms <- as.numeric(as.POSIXct(breaks_x, tz = "UTC")) * 1000
      p <- p %>% layout(
        xaxis = list(
          type = "date",
          title = list(text = tr("trends.chart.axis.date"), standoff = 12),
          tickmode = "array",
          tickvals = tickvals_ms,
          ticktext = format(breaks_x, tick_fmt),
          tickangle = if (dias_rango <= 31) -25 else -45,
          tickfont = list(size = 11),
          zeroline = FALSE,
          showgrid = TRUE,
          range = as.numeric(as.POSIXct(rango, tz = "UTC")) * 1000
        ),
        yaxis = list(title = tr("trends.chart.axis.frequency"), zeroline = FALSE, showgrid = TRUE),
        legend = list(orientation = "v", x = 0.99, xanchor = "right", y = 0.99, yanchor = "top",
                      bgcolor = "rgba(255,255,255,0.85)", bordercolor = "#ccc", borderwidth = 1,
                      title = list(text = tr("trends.chart.legend.term")), font = list(size = 10, family = "Arial, sans-serif"),
                      tracegroupgap = 0),
        margin = list(b = 60, t = 30, l = 60, r = 30)
      )
    }
    p %>% descargable(tr("trends.evolution.title"), volumen()$total)
  })

  output$grafico_top_terminos <- renderPlotly({
    top <- top_30_df()
    if (nrow(top) == 0) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(
          text = tr("trends.top_terms_chart.no_data"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE, font = list(size = 14)
        ) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }

    if (store_disponible() && requireNamespace("proxy", quietly = TRUE)) {
      top_df <- tryCatch({
        emb_fn <- ragnar::embed_ollama(base_url = ollama_base_url, model = "nomic-embed-text")
        emb_mat <- emb_fn(top$termino)
        sim_mat <- as.matrix(proxy::simil(emb_mat, method = "cosine"))
        dist_mat <- as.dist(1 - sim_mat)
        hc <- hclust(dist_mat, method = "complete")
        clusters <- cutree(hc, h = 0.4)
        top$cluster <- clusters
        top %>%
          dplyr::group_by(cluster) %>%
          dplyr::mutate(cluster_label = termino[which.max(total)]) %>%
          dplyr::group_by(cluster_label) %>%
          dplyr::summarise(
            total = sum(total),
            terminos = paste(termino, collapse = ", "),
            .groups = "drop"
          ) %>%
          dplyr::arrange(total) %>%
          dplyr::rename(termino = cluster_label)
      }, error = function(e) NULL)
      if (!is.null(top_df)) {
        return(
          plot_ly(
            x = top_df$total,
            y = factor(top_df$termino, levels = top_df$termino),
            type = "bar", orientation = "h",
            customdata = top_df$terminos,
            marker = list(
              color = colorRampPalette(c("#6c9bd1", "#0d6efd"))(nrow(top_df)),
              line = list(color = "rgba(255,255,255,0)", width = 0)
            ),
            hovertemplate = paste0("<b>%{y}</b><br>", tr("trends.top_terms_chart.hover.frequency"), "%{x:,.0f}<br>", tr("trends.top_terms_chart.hover.terms"), "%{customdata}<extra></extra>")
          ) %>%
          layout(
            xaxis = list(title = tr("trends.top_terms_chart.axis.total_frequency"), zeroline = FALSE, showgrid = TRUE, gridcolor = "#eee"),
            yaxis = list(title = NULL, tickfont = list(size = 11)),
            margin = list(l = 140, r = 30, t = 20, b = 50),
            plot_bgcolor = "#ffffff",
            paper_bgcolor = "#ffffff"
          ) %>%
          descargable(tr("trends.top_terms.title"), volumen()$total)
        )
      }
    }

    top <- top[order(top$total), ]
    plot_ly(
      x = top$total,
      y = factor(top$termino, levels = top$termino),
      type = "bar", orientation = "h",
      marker = list(
        color = colorRampPalette(c("#6c9bd1", "#0d6efd"))(nrow(top)),
        line = list(color = "rgba(255,255,255,0)", width = 0)
      ),
      hovertemplate = paste0("<b>%{y}</b><br>", tr("trends.top_terms_chart.hover.frequency"), "%{x:,.0f}<extra></extra>")
    ) %>%
    layout(
      xaxis = list(title = tr("trends.top_terms_chart.axis.total_frequency"), zeroline = FALSE, showgrid = TRUE, gridcolor = "#eee"),
      yaxis = list(title = NULL, tickfont = list(size = 11)),
      margin = list(l = 140, r = 30, t = 20, b = 50),
      plot_bgcolor = "#ffffff",
      paper_bgcolor = "#ffffff"
    ) %>%
    descargable(tr("trends.top_terms.title"), volumen()$total)
  })

  output$paginacion_noticias <- renderUI({
    total <- total_noticias_rango()
    dir <- orden_fecha()
    flecha <- if (dir == "DESC") "\u2193" else "\u2191"
    sort_link <- actionLink("toggle_fecha_orden",
      label = paste0(tr("trends.pagination.date_sort"), " ", flecha),
      style = "font-size: 0.85em; cursor: pointer;"
    )
    if (total == 0) return(tagList(sort_link, tags$p(tr("trends.pagination.no_news"))))
    pg <- page_noticias()
    desde <- (pg - 1L) * 5L + 1L
    hasta <- as.integer(min(pg * 5L, total))
    tagList(
      tags$div(style = "display: flex; align-items: center; gap: 1rem; margin-bottom: 4px;",
        sort_link,
        tags$span(class = "small-metric", paste0(tr("trends.pagination.showing"), " ", desde, "-", hasta, " ", tr("trends.pagination.of"), " ", format(as.integer(total), big.mark = ".", decimal.mark = ","), " ", tr("trends.pagination.per_page")))
      )
    )
  })

  output$controles_pagina <- renderUI({
    total <- total_noticias_rango()
    if (total == 0) return(NULL)
    npag <- max(1L, ceiling(total / 5L))
    pg <- page_noticias()
    tagList(
      tags$div(style = "margin-top: 12px;"),
      actionButton("pag_prev", tr("trends.pagination.prev"), class = "btn-sm", disabled = pg <= 1L),
      tags$span(style = "margin: 0 10px;", paste(tr("trends.pagination.page"), pg, tr("trends.pagination.of"), npag)),
      actionButton("pag_next", tr("trends.pagination.next"), class = "btn-sm", disabled = pg >= npag)
    )
  })

  observeEvent(input$pag_prev, {
    if (page_noticias() > 1L) page_noticias(page_noticias() - 1L)
  })
  observeEvent(input$pag_next, {
    total <- total_noticias_rango()
    npag <- max(1L, ceiling(total / 5L))
    if (page_noticias() < npag) page_noticias(page_noticias() + 1L)
  })

  output$tabla_noticias <- renderTable({
    t <- tabla_noticias()
    if (nrow(t) == 0) return(setNames(data.frame(htmltools::htmlEscape(tr("trends.table.no_news_page"))), " "))
    # sanitize.text.function es la identidad (para poder mostrar el enlace),
    # así que TODO texto que viene de la BD (titulares/URLs scrapeados) se
    # escapa aquí. El enlace solo se arma si la URL es http(s).
    esc <- function(x) { x <- as.character(x); ifelse(is.na(x), "", htmltools::htmlEscape(x)) }
    texto_enlace <- tr("trends.table.col.link")
    t$url <- vapply(as.character(t$url), function(u) {
      if (is.na(u) || !grepl("^https?://", u, ignore.case = TRUE)) return("")
      as.character(tags$a(href = u, target = "_blank", rel = "noopener noreferrer", texto_enlace))
    }, character(1L), USE.NAMES = FALSE)
    t$titulo <- esc(substr(t$titulo, 1, 70))
    t$fecha <- esc(t$fecha)
    t$medio <- esc(t$medio)
    names(t)[names(t) == "titulo"] <- tr("trends.table.col.title")
    names(t)[names(t) == "fecha"] <- tr("trends.table.col.date")
    names(t)[names(t) == "medio"] <- tr("trends.table.col.media")
    names(t)[names(t) == "url"] <- ""
    t
  }, striped = TRUE, hover = TRUE, sanitize.text.function = function(x) x)
