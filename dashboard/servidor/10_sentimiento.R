  # Reactivo: sentimiento por fuente
  sentimiento_por_fuente <- reactive({
    f <- fechas()
    start <- sent_inicio(f$start)
    if (!is.null(sent_patron())) {
      d <- sent_datos_rango(start, f$end)
      if (nrow(d) == 0L)
        return(data.frame(medio = character(), sentimiento = character(), n = integer()))
      out <- aggregate(rep(1L, nrow(d)),
        by = list(medio = d$fuente, sentimiento = d$sentimiento), FUN = sum)
      names(out)[3L] <- "n"
      return(out[order(out$medio, out$sentimiento), , drop = FALSE])
    }
    fp <- sent_con_palabras("", list(start, f$end))
    q <- paste0("
      SELECT n.fuente AS medio, ns.sentimiento, COUNT(*) AS n
      FROM noticias n
      JOIN noticias_sentimiento ns ON ns.id = n.id
      WHERE n.fecha >= $1 AND n.fecha <= $2", fp$cond, "
      GROUP BY n.fuente, ns.sentimiento
      ORDER BY n.fuente, ns.sentimiento
    ")
    tryCatch(
      {
        r <- dbGetQuery(pool, q, params = fp$params)
        if (nrow(r) > 0L) r$n <- as.integer(as.numeric(r$n))
        r
      },
      error = function(e) data.frame(medio = character(), sentimiento = character(), n = integer())
    )
  })

  # ---- Sentimiento: helpers y paleta ----
  COL_SENT <- c(positivo = "#16a34a", neutral = "#94a3b8", negativo = "#dc2626")
  NOMBRES_MEDIOS <- c(
    "24horas"="24 Horas","adnradio"="ADN Radio","agricultura"="Agricultura","biobio"="Radio BíoBío",
    "chvnoticias"="CHV Noticias","ciper"="Ciper","cnnchile"="CNN Chile","cooperativa"="Cooperativa",
    "diariofinanciero"="D. Financiero","elciudadano"="El Ciudadano","eldinamo"="El Dínamo",
    "elmostrador"="El Mostrador","elsiglo"="El Siglo","emol"="Emol","exante"="Ex-Ante",
    "lacuarta"="La Cuarta","lahora"="La Hora","lanacion"="La Nación","latercera"="La Tercera",
    "meganoticias"="Meganoticias","publimetro"="Publimetro","radiouchile"="Radio U. de Ch.",
    "t13"="T13","theclinic"="The Clinic","redgol"="RedGol","lasegunda"="La Segunda",
    "eldesconcierto"="El Desconcierto","quintopoder"="El Quinto Poder","izquierdadiario"="La Izquierda Diario")
  nombres_medios <- function(x) { y <- NOMBRES_MEDIOS[x]; y[is.na(y)] <- x[is.na(y)]; unname(y) }
  sent_sin_datos <- function(msg = tr("sent.no_data")) {
    plot_ly(type = "scatter", mode = "markers") %>%
      add_annotations(text = msg, x = 0.5, y = 0.5, xref = "paper", yref = "paper",
                      showarrow = FALSE, font = list(size = 15, color = "#94a3b8", family = "Inter, sans-serif")) %>%
      layout(xaxis = list(showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE),
             yaxis = list(showticklabels = FALSE, showgrid = FALSE, zeroline = FALSE)) %>%
      config(displayModeBar = FALSE)
  }

  # ---- Estado de filtros del tab de sentimiento ----
  medio_sel <- reactive({ m <- input$sent_filtro_medio; if (is.null(m) || !nzchar(m)) "todos" else m })
  tono_sel  <- reactiveVal("todos")
  # clic en la barra: alterna el tono (clic en el activo, o "× limpiar", vuelve a todos)
  observeEvent(input$sent_bar_click, {
    clic <- input$sent_bar_click
    if (is.null(clic)) return()
    if (identical(clic, "__clear__")) { tono_sel("todos"); return() }
    tono_sel(if (identical(tono_sel(), clic)) "todos" else clic)
  })
  # al cambiar de medio, resetear el filtro de tono
  observeEvent(medio_sel(), { tono_sel("todos") }, ignoreInit = TRUE)

  # Sentimiento usa la misma selección explícita de Tendencias y Medios.
  # Las dos palabras marcadas por defecto en Tendencias no activan el filtro.
  sent_palabras <- reactive({
    sel <- seleccion_compartida()
    if (is.null(sel)) character(0) else sel
  })
  sent_patron <- reactive({
    patron_titulares(sent_palabras())
  })
  # Agrega "AND n.titulo ~* $k" a la condición SQL de una consulta del tab.
  sent_con_palabras <- function(cond, params) {
    pat <- sent_patron()
    if (is.null(pat)) return(list(cond = cond, params = params))
    params <- c(params, list(pat))
    list(cond = paste0(cond, sprintf(" AND n.titulo ~* $%d", length(params))), params = params)
  }
  # Una sola búsqueda por selección y rango. Todas las tarjetas, gráficos y
  # la tabla usan estas mismas filas, en vez de repetir el regex en PostgreSQL.
  sent_datos_palabras <- reactive({
    pat <- sent_patron()
    if (is.null(pat)) return(NULL)
    f <- fechas()
    start <- sent_inicio(f$start)
    len <- as.integer(f$end - start) + 1L
    tryCatch(dbGetQuery(pool, "
      SELECT n.fecha, n.fuente, n.titulo, ns.sentimiento, ns.confianza, ns.procesado_en
      FROM noticias n JOIN noticias_sentimiento ns ON ns.id = n.id
      WHERE n.fecha BETWEEN $1 AND $2 AND n.titulo ~* $3",
      params = list(start - len, f$end, pat)),
      error = function(e) {
        message("[sentimiento] Filtro de palabras: ", e$message)
        data.frame(fecha = as.Date(character()), fuente = character(), titulo = character(),
                   sentimiento = character(), confianza = numeric(),
                   procesado_en = as.POSIXct(character()))
      })
  })
  sent_datos_rango <- function(start, end, medio = "todos", tono = "todos") {
    d <- sent_datos_palabras()
    if (is.null(d)) return(NULL)
    keep <- d$fecha >= start & d$fecha <= end
    if (medio != "todos") keep <- keep & d$fuente == medio
    if (tono != "todos") keep <- keep & d$sentimiento == tono
    d[keep, , drop = FALSE]
  }
  # subtítulo dinámico
  output$sent_subtitulo <- renderUI({
    m <- medio_sel()
    tags$p(class = "sent-hint", if (m == "todos")
      tr("sent.subtitle.all_media")
      else paste0(tr("sent.subtitle.showing_prefix"), " ", nombres_medios(m)))
  })

  # ---- Cobertura real del análisis de sentimiento ----
  # No sirve el MIN/MAX global: existe una isla dic-2022/ene-2023 clasificada con
  # un modelo antiguo de menor calidad (qwen2.5:3b) y luego nada hasta 2026.
  # La cobertura vigente es el bloque contiguo MÁS RECIENTE de meses con
  # clasificación real; el tab se limita a ese bloque para ser coherente.
  sent_cobertura_fechas <- reactive({
    r <- tryCatch(dbGetQuery(pool, "
      SELECT date_trunc('month', n.fecha)::date::text AS mes,
             COUNT(*)::int AS clasif,
             MIN(n.fecha)::text AS desde_mes,
             MAX(n.fecha)::text AS hasta_mes
      FROM noticias n JOIN noticias_sentimiento ns ON ns.id = n.id
      GROUP BY 1 ORDER BY 1 DESC"),
      error = function(e) NULL)
    if (is.null(r) || nrow(r) == 0L) return(NULL)
    r <- r[r$clasif >= 200L, , drop = FALSE]  # meses con clasificación real, no residuos
    if (nrow(r) == 0L) return(NULL)
    meses <- as.Date(r$mes)
    fin <- 1L
    while (fin < nrow(r) && seq(meses[fin], by = "-1 month", length.out = 2L)[2L] == meses[fin + 1L])
      fin <- fin + 1L
    list(desde = as.Date(min(r$desde_mes[seq_len(fin)])),
         hasta = as.Date(max(r$hasta_mes[seq_len(fin)])))
  })

  # Inicio efectivo de las consultas del tab: nunca antes de la cobertura vigente
  sent_inicio <- function(f_start) {
    cob <- sent_cobertura_fechas()
    s <- max(f_start, FECHA_DESDE_DASHBOARD)
    if (!is.null(cob)) s <- max(s, cob$desde)
    s
  }

  # Aviso cuando el rango elegido va más allá de lo clasificado (p. ej. desde 2018):
  # sin esto, el usuario asume que el sentimiento cubre todo el rango de fechas.
  output$sent_aviso_rango <- renderUI({
    cob <- sent_cobertura_fechas()
    if (is.null(cob)) return(NULL)
    f <- fechas()
    start <- max(f$start, FECHA_DESDE_DASHBOARD)
    if (start >= cob$desde && f$end <= cob$hasta) return(NULL)
    div(class = "sent-aviso-rango",
      tags$span("⚠"),
      tags$span(HTML(sprintf(
        tr("sent.coverage_notice"),
        format(cob$desde, "%d-%m-%Y"), format(cob$hasta, "%d-%m-%Y")))))
  })

  # ---- Reactivo: distribución del período (+ período anterior para tendencia) ----
  sent_counts_rango <- function(start, end, medio = "todos") {
    if (!is.null(sent_patron())) {
      d <- sent_datos_rango(start, end, medio)
      return(setNames(as.integer(table(factor(d$sentimiento,
        levels = c("positivo", "neutral", "negativo")))),
        c("positivo", "neutral", "negativo")))
    }
    cond <- ""; params <- list(start, end)
    if (medio != "todos") { params <- c(params, list(medio)); cond <- " AND n.fuente = $3" }
    fp <- sent_con_palabras(cond, params); cond <- fp$cond; params <- fp$params
    r <- tryCatch(dbGetQuery(pool, paste0("
      SELECT ns.sentimiento, COUNT(*)::int n
      FROM noticias n JOIN noticias_sentimiento ns ON ns.id = n.id
      WHERE n.fecha >= $1 AND n.fecha <= $2", cond, " GROUP BY ns.sentimiento"),
      params = params), error = function(e) NULL)
    v <- c(positivo = 0L, neutral = 0L, negativo = 0L)
    if (!is.null(r) && nrow(r) > 0L) v[r$sentimiento] <- as.integer(r$n)
    v
  }
  sentimiento_periodo <- reactive({
    f <- fechas(); start <- sent_inicio(f$start); end <- f$end; m <- medio_sel()
    len <- as.integer(end - start) + 1L
    cur <- sent_counts_rango(start, end, m)
    prev <- sent_counts_rango(start - len, start - 1L, m)
    tot <- sum(cur); totp <- sum(prev)
    list(
      cur = cur, tot = tot,
      pct = if (tot > 0) round(100 * cur / tot) else c(positivo = 0, neutral = 0, negativo = 0),
      net = if (tot > 0) (cur["positivo"] - cur["negativo"]) / tot * 100 else 0,
      net_prev = if (totp > 0) (prev["positivo"] - prev["negativo"]) / totp * 100 else NA_real_
    )
  })

  # ---- Card de tono neto (acento de color según el ánimo dominante) ----
  output$sent_hero_net <- renderUI({
    s <- sentimiento_periodo()
    if (s$tot == 0L) return(div(class = "sent-net-card neu",
      div(class = "lbl", tr("sent.hero.title")), div(class = "big", "—"),
      div(class = "desc", tr("sent.hero.no_data"))))
    net <- round(s$net)
    cls  <- if (net <= -8) "neg" else if (net >= 8) "pos" else "neu"
    desc <- if (net <= -8) tr("sent.hero.dominant_negative")
            else if (net >= 8) tr("sent.hero.dominant_positive")
            else tr("sent.hero.balanced")
    delta <- if (is.na(s$net_prev)) NA_real_ else net - round(s$net_prev)
    vs <- if (is.na(delta)) NULL else div(class = "vs",
      sprintf("%s %d %s", if (delta > 0) "▲" else if (delta < 0) "▼" else "→", abs(delta), tr("sent.hero.vs_previous")))
    div(class = paste("sent-net-card", cls),
      div(class = "lbl", tr("sent.hero.title")),
      div(class = "big", sprintf("%+d", net)),
      div(class = "desc", desc),
      vs)
  })

  # ---- Barra 100% interactiva (clic = filtro de tono de la tabla) ----
  output$sent_barra_periodo <- renderUI({
    s <- sentimiento_periodo()
    if (s$tot == 0L) return(div(class = "small-metric", tr("sent.bar.no_data")))
    fr <- s$cur / s$tot * 100
    activo <- tono_sel()
    seg <- function(tono, cls, val) {
      if (val <= 0) return(NULL)
      div(class = trimws(paste("seg", cls, if (identical(activo, tono)) "active" else "")),
          onclick = sprintf("Shiny.setInputValue('sent_bar_click','%s',{priority:'event'})", tono),
          style = sprintf("flex-basis:%.4f%%;", val),
          if (val >= 8) paste0(round(val), "%") else "")
    }
    chip_cls <- c(negativo = "neg", neutral = "neu", positivo = "pos")
    chip_lab <- c(negativo = tr("sent.chip.negative"), neutral = tr("sent.chip.neutral"), positivo = tr("sent.chip.positive"))
    filtro_info <- if (activo != "todos")
      div(class = "sent-filtro-activo",
        tags$span(paste0(tr("sent.bar.filtered_to"), " ")),
        tags$span(class = paste("sent-chip", chip_cls[[activo]]), chip_lab[[activo]]),
        tags$button(class = "limpiar", type = "button",
          onclick = "Shiny.setInputValue('sent_bar_click','__clear__',{priority:'event'})", tr("sent.bar.clear")))
    else
      div(class = "sent-filtro-activo",
        tags$span(style = "color:#94a3b8;", tr("sent.bar.click_hint")))
    tagList(
      div(class = trimws(paste("sent-bar", if (activo != "todos") "has-sel" else "")),
        seg("negativo", "neg", fr["negativo"]),
        seg("neutral",  "neu", fr["neutral"]),
        seg("positivo", "pos", fr["positivo"])),
      div(class = "sent-legend vals",
        span(tags$i(style = "background:#dc2626"), paste0(tr("sent.legend.negative"), " ", round(fr["negativo"]), "%")),
        span(tags$i(style = "background:#94a3b8"), paste0(tr("sent.legend.neutral"), " ", round(fr["neutral"]), "%")),
        span(tags$i(style = "background:#16a34a"), paste0(tr("sent.legend.positive"), " ", round(fr["positivo"]), "%"))),
      filtro_info
    )
  })

  # ---- Evolución del tono (área 100% + línea de tono neto) ----
  sentimiento_evolucion <- reactive({
    f <- fechas(); start <- sent_inicio(f$start); end <- f$end; m <- medio_sel()
    f <- list(start = start, end = end,
              anos = as.numeric(difftime(end, start, units = "days")) / 365.25,
              por_ano = as.numeric(difftime(end, start, units = "days")) / 365.25 > 2)
    if (!is.null(sent_patron())) {
      d <- sent_datos_rango(start, end, m)
      if (nrow(d) == 0L) return(data.frame())
      periodo <- switch(gran_tiempo(f),
        day = d$fecha,
        month = as.Date(format(d$fecha, "%Y-%m-01")),
        year = as.Date(format(d$fecha, "%Y-01-01")))
      out <- aggregate(rep(1L, nrow(d)),
        by = list(periodo = periodo, sentimiento = d$sentimiento), FUN = sum)
      names(out)[3L] <- "n"
      return(out[order(out$periodo, out$sentimiento), , drop = FALSE])
    }
    cond <- ""; params <- list(start, end)
    if (m != "todos") { params <- c(params, list(m)); cond <- " AND n.fuente = $3" }
    fp <- sent_con_palabras(cond, params); cond <- fp$cond; params <- fp$params
    tryCatch(dbGetQuery(pool, paste0("
      SELECT date_trunc('", gran_tiempo(f), "', n.fecha)::date AS periodo, ns.sentimiento, COUNT(*)::int n
      FROM noticias n JOIN noticias_sentimiento ns ON ns.id = n.id
      WHERE n.fecha >= $1 AND n.fecha <= $2", cond, " GROUP BY 1, 2 ORDER BY 1"),
      params = params), error = function(e) data.frame())
  })
  output$grafico_sent_evolucion <- renderPlotly({
    d <- sentimiento_evolucion()
    if (is.null(d) || nrow(d) == 0L) return(sent_sin_datos())
    periodos <- sort(unique(d$periodo))
    w <- function(s) { v <- setNames(rep(0L, length(periodos)), as.character(periodos));
      sub <- d[d$sentimiento == s, ]; v[as.character(sub$periodo)] <- as.integer(sub$n); as.integer(v) }
    neg <- w("negativo"); neu <- w("neutral"); pos <- w("positivo")
    tot <- neg + neu + pos; tot[tot == 0] <- 1L
    net <- round((pos - neg) / tot * 100)
    periodoD <- as.Date(periodos)
    # El eje X cubre el rango que eligió la persona, no solo el tramo con
    # titulares clasificados: así el gráfico sigue su cronología, y la parte
    # sin clasificar se ve marcada en vez de desaparecer.
    f0 <- fechas()
    desde_pedido <- max(f0$start, FECHA_DESDE_DASHBOARD)
    inicio_datos <- sent_inicio(f0$start)
    eje_desde <- min(desde_pedido, min(periodoD))
    sombra <- if (inicio_datos > desde_pedido) list(list(
      type = "rect", xref = "x", yref = "paper", layer = "below",
      x0 = format(desde_pedido), x1 = format(inicio_datos), y0 = 0, y1 = 1,
      fillcolor = "rgba(148,163,184,0.12)", line = list(width = 0))) else list()
    nota <- if (inicio_datos > desde_pedido) list(list(
      x = format(desde_pedido + as.integer(inicio_datos - desde_pedido) / 2), y = 0.5,
      xref = "x", yref = "paper", showarrow = FALSE,
      text = tr("sent.evolution.unclassified"), font = list(size = 12, color = "#94a3b8"))) else list()
    plot_ly() %>%
      add_trace(x = periodoD, y = neg, name = tr("sent.legend.negative"), type = "scatter", mode = "none",
                stackgroup = "one", groupnorm = "percent", fillcolor = COL_SENT["negativo"],
                hovertemplate = paste0("%{y:.0f}%<extra>", tr("sent.legend.negative"), "</extra>")) %>%
      add_trace(x = periodoD, y = neu, name = tr("sent.legend.neutral"), type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = COL_SENT["neutral"],
                hovertemplate = paste0("%{y:.0f}%<extra>", tr("sent.legend.neutral"), "</extra>")) %>%
      add_trace(x = periodoD, y = pos, name = tr("sent.legend.positive"), type = "scatter", mode = "none",
                stackgroup = "one", fillcolor = COL_SENT["positivo"],
                hovertemplate = paste0("%{y:.0f}%<extra>", tr("sent.legend.positive"), "</extra>")) %>%
      add_trace(x = periodoD, y = net, name = tr("sent.legend.net_tone"), type = "scatter", mode = "lines+markers",
                yaxis = "y2", line = list(color = "#0f172a", width = 2),
                marker = list(size = 4, color = "#0f172a"),
                hovertemplate = paste0(tr("sent.chart.hover.net_tone"), "%{y}<extra></extra>")) %>%
      layout(font = list(family = "Inter, sans-serif"),
        xaxis = list(title = "", showgrid = FALSE, type = "date",
                     range = c(format(eje_desde), format(f0$end))),
        shapes = sombra, annotations = nota,
        yaxis = list(title = tr("sent.chart.axis.composition"), ticksuffix = "%", range = c(0, 100), showgrid = FALSE),
        yaxis2 = list(title = tr("sent.legend.net_tone"), overlaying = "y", side = "right", range = c(-100, 100),
                      zeroline = TRUE, zerolinecolor = "#cbd5e1", showgrid = FALSE),
        legend = list(orientation = "h", x = 0, y = 1.13, font = list(size = 11)),
        hovermode = "x unified", margin = list(t = 34, b = 28, l = 52, r = 56)) %>%
      config(displayModeBar = FALSE, locale = current_lang())
  })

  # ---- Por medio (100% apilado horizontal, ordenado por tono neto) ----
  output$grafico_sentimiento_por_fuente <- renderPlotly({
    d <- sentimiento_por_fuente()
    if (nrow(d) == 0L) return(sent_sin_datos())
    medios <- unique(d$medio)
    mat <- function(s) { v <- setNames(rep(0L, length(medios)), medios);
      sub <- d[d$sentimiento == s, ]; v[sub$medio] <- as.integer(sub$n); v }
    neg <- mat("negativo"); neu <- mat("neutral"); pos <- mat("positivo")
    tot <- neg + neu + pos
    keep <- tot >= 10L                      # ocultar medios con muy pocos clasificados (ruido)
    if (!any(keep)) keep <- rep(TRUE, length(tot))
    medios <- medios[keep]; neg <- neg[keep]; neu <- neu[keep]; pos <- pos[keep]; tot <- tot[keep]
    totp <- ifelse(tot == 0, 1, tot)
    pneg <- neg / totp * 100; pneu <- neu / totp * 100; ppos <- pos / totp * 100
    ord <- order(ppos - pneg)               # ascendente → más positivo arriba (barras h se apilan de abajo)
    nm <- nombres_medios(medios[ord]); yf <- factor(nm, levels = nm)
    plot_ly() %>%
      add_trace(y = yf, x = pneg[ord], name = tr("sent.legend.negative"), type = "bar", orientation = "h",
                marker = list(color = COL_SENT["negativo"]), customdata = neg[ord],
                hovertemplate = paste0("%{x:.0f}%  (%{customdata})<extra>", tr("sent.legend.negative"), "</extra>")) %>%
      add_trace(y = yf, x = pneu[ord], name = tr("sent.legend.neutral"), type = "bar", orientation = "h",
                marker = list(color = COL_SENT["neutral"]), customdata = neu[ord],
                hovertemplate = paste0("%{x:.0f}%  (%{customdata})<extra>", tr("sent.legend.neutral"), "</extra>")) %>%
      add_trace(y = yf, x = ppos[ord], name = tr("sent.legend.positive"), type = "bar", orientation = "h",
                marker = list(color = COL_SENT["positivo"]), customdata = pos[ord],
                hovertemplate = paste0("%{x:.0f}%  (%{customdata})<extra>", tr("sent.legend.positive"), "</extra>")) %>%
      layout(barmode = "stack", font = list(family = "Inter, sans-serif"),
        xaxis = list(title = "", ticksuffix = "%", range = c(0, 100), showgrid = FALSE),
        yaxis = list(title = "", automargin = TRUE),
        legend = list(orientation = "h", x = 0, y = 1.04, font = list(size = 11)),
        margin = list(t = 26, b = 20, l = 10, r = 12)) %>%
      config(displayModeBar = FALSE, locale = current_lang())
  })

  # ---- Evolución en el tiempo, y debajo el ranking de medios (cuando es "Todos") ----
  output$sent_bento <- renderUI({
    evo <- div(class = "chart-card",
      h4(tr("sent.bento.evolution.title")),
      tags$p(class = "small-metric", tr("sent.bento.evolution.hint")),
      plotlyOutput("grafico_sent_evolucion", height = "400px"))
    if (medio_sel() == "todos") {
      tagList(evo,
        div(class = "chart-card",
          h4(tr("sent.bento.by_outlet.title")),
          tags$p(class = "small-metric", tr("sent.bento.by_outlet.hint")),
          if (!is.null(sent_patron())) tags$p(class = "small-metric", tr("sent.words.by_outlet_note")),
          plotlyOutput("grafico_sentimiento_por_fuente", height = "640px")))
    } else {
      evo
    }
  })

  # ---- Poblar selector de medios (los que tienen sentimiento) ----
  observe({
    meds <- tryCatch(dbGetQuery(pool,
      "SELECT DISTINCT n.fuente AS f FROM noticias n JOIN noticias_sentimiento ns ON ns.id = n.id ORDER BY 1")$f,
      error = function(e) character(0))
    if (length(meds) == 0L) return()
    ch <- setNames(meds, nombres_medios(meds))
    ch <- ch[order(names(ch))]
    sel <- isolate(input$sent_filtro_medio); if (is.null(sel)) sel <- "todos"
    updateSelectInput(session, "sent_filtro_medio",
      choices = c(setNames("todos", tr("sent.distribution.all_media")), ch), selected = sel)
  })

  # ---- Tabla de titulares: filtros compartidos + paginación (10 por página) ----
  sent_pagina <- reactiveVal(1L)
  sent_filtros_sql <- reactive({
    f <- fechas(); start <- sent_inicio(f$start); end <- f$end
    filtro <- tono_sel(); medio <- medio_sel()
    conds  <- "WHERE n.fecha >= $1 AND n.fecha <= $2"
    params <- list(start, end)
    if (filtro %in% c("negativo", "neutral", "positivo")) {
      params <- c(params, list(filtro)); conds <- paste0(conds, sprintf(" AND ns.sentimiento = $%d", length(params)))
    }
    if (nzchar(medio) && medio != "todos") {
      params <- c(params, list(medio)); conds <- paste0(conds, sprintf(" AND n.fuente = $%d", length(params)))
    }
    fp <- sent_con_palabras(conds, params)
    list(conds = fp$cond, params = fp$params)
  })
  observeEvent(list(tono_sel(), medio_sel(), fechas(), sent_patron()), { sent_pagina(1L) }, ignoreInit = TRUE)
  sent_tabla_filtrada <- reactive({
    if (is.null(sent_patron())) return(NULL)
    f <- fechas()
    sent_datos_rango(sent_inicio(f$start), f$end, medio_sel(), tono_sel())
  })
  sent_titulares_total <- reactive({
    d <- sent_tabla_filtrada()
    if (!is.null(d)) return(nrow(d))
    fp <- sent_filtros_sql()
    tryCatch(dbGetQuery(pool, paste0(
      "SELECT COUNT(*)::int n FROM noticias n JOIN noticias_sentimiento ns ON ns.id = n.id ", fp$conds),
      params = fp$params)$n, error = function(e) 0L)
  })
  sentimiento_titulares <- reactive({
    off <- (sent_pagina() - 1L) * 10L
    d <- sent_tabla_filtrada()
    if (!is.null(d)) {
      cols <- c("fecha", "fuente", "titulo", "sentimiento", "confianza")
      if (off >= nrow(d)) return(d[FALSE, cols, drop = FALSE])
      d <- d[order(d$fecha, d$procesado_en, decreasing = TRUE), , drop = FALSE]
      return(d[seq.int(off + 1L, min(off + 10L, nrow(d))), cols, drop = FALSE])
    }
    fp <- sent_filtros_sql()
    tryCatch(dbGetQuery(pool, paste0(
      "SELECT n.fecha, n.fuente, n.titulo, ns.sentimiento, ns.confianza
       FROM noticias n JOIN noticias_sentimiento ns ON ns.id = n.id ", fp$conds,
      " ORDER BY n.fecha DESC, ns.procesado_en DESC LIMIT 10 OFFSET ", off),
      params = fp$params), error = function(e) data.frame())
  })
  observeEvent(input$sent_pag_prev, { if (sent_pagina() > 1L) sent_pagina(sent_pagina() - 1L) })
  observeEvent(input$sent_pag_next, {
    np <- max(1L, ceiling(sent_titulares_total() / 10L))
    if (sent_pagina() < np) sent_pagina(sent_pagina() + 1L)
  })
  output$sent_paginacion <- renderUI({
    total <- sent_titulares_total()
    if (total == 0L) return(NULL)
    np <- max(1L, ceiling(total / 10L)); pg <- min(sent_pagina(), np)
    desde <- (pg - 1L) * 10L + 1L; hasta <- as.integer(min(pg * 10L, total))
    div(style = "display:flex; align-items:center; justify-content:space-between; gap:12px; margin-top:14px; flex-wrap:wrap;",
      tags$span(class = "small-metric", style = "margin:0;",
        sprintf("%s %d–%d %s %s", tr("sent.pagination.showing"), desde, hasta, tr("trends.pagination.of"), format(as.integer(total), big.mark = ".", decimal.mark = ","))),
      div(style = "display:flex; align-items:center; gap:10px;",
        actionButton("sent_pag_prev", tr("trends.pagination.prev"), class = "btn-sm", disabled = pg <= 1L),
        tags$span(class = "small-metric", style = "margin:0;", sprintf("%s %d %s %d", tr("trends.pagination.page"), pg, tr("trends.pagination.of"), np)),
        actionButton("sent_pag_next", tr("trends.pagination.next"), class = "btn-sm", disabled = pg >= np))
    )
  })
  output$tabla_sent_titulares <- renderUI({
    d <- sentimiento_titulares()
    if (is.null(d) || nrow(d) == 0L)
      return(div(class = "small-metric", tr("sent.table.no_headlines")))
    cls_map <- c(positivo = "pos", neutral = "neu", negativo = "neg")
    lab_map <- c(positivo = tr("sent.legend.positive"), neutral = tr("sent.legend.neutral"), negativo = tr("sent.legend.negative"))
    filas <- lapply(seq_len(nrow(d)), function(i) {
      s <- d$sentimiento[i]; conf <- d$confianza[i]
      tags$tr(
        tags$td(class = "meta-celda",
          tags$span(class = "fecha", format(as.Date(d$fecha[i]), "%d-%m-%Y")),
          tags$span(class = "medio", nombres_medios(d$fuente[i]))),
        tags$td(d$titulo[i]),
        tags$td(style = "width:1%; text-align:center;",
          tags$span(class = paste("sent-chip", cls_map[[s]]), lab_map[[s]])),
        tags$td(class = "conf", if (is.na(conf)) "" else paste0(conf, "%"))
      )
    })
    tags$table(class = "sent-tabla", tags$tbody(filas))
  })

  # ---- Nota de transparencia / cobertura ----
  output$sent_meta <- renderUI({
    f <- fechas(); start <- sent_inicio(f$start); end <- f$end
    m <- tryCatch(dbGetQuery(pool, "
      SELECT COUNT(ns.id)::int clasif, COUNT(*)::int total,
             ROUND(AVG(ns.confianza))::int conf, MAX(ns.modelo) modelo
      FROM noticias n LEFT JOIN noticias_sentimiento ns ON ns.id = n.id
      WHERE n.fecha >= $1 AND n.fecha <= $2 AND n.titulo IS NOT NULL",
      params = list(start, end)), error = function(e) NULL)
    if (is.null(m) || is.na(m$total) || m$total == 0L) return(NULL)
    cob <- round(100 * m$clasif / m$total)
    modelo <- if (is.na(m$modelo)) "—" else htmltools::htmlEscape(m$modelo)
    conf <- if (is.na(m$conf)) "s/d" else paste0(m$conf, "%")
    div(class = "sent-meta", HTML(sprintf(
      tr("sent.meta.coverage"),
      format(m$clasif, big.mark = ".", decimal.mark = ","), format(m$total, big.mark = ".", decimal.mark = ","), cob, modelo, conf)))
  })

  # Poblar selector de medio para gráfico de actores (usa medios ya disponibles en sentimiento_por_fuente)
  observe({
    medios_disp <- sort(unique(sentimiento_por_fuente()$medio))
    if (length(medios_disp) == 0L) medios_disp <- character(0L)
    updateSelectInput(session, "medio_actor_sentimiento",
      choices = medios_disp,
      selected = if (length(medios_disp) > 0L) medios_disp[1] else NULL)
  })

  # Reactivo: sentimiento por actor político para el medio seleccionado
  sentimiento_por_actor <- reactive({
    req(input$medio_actor_sentimiento)
    f <- fechas()
    start <- sent_inicio(f$start)
    tipos <- if (!is.null(input$tipo_actor_filtro) && length(input$tipo_actor_filtro) > 0)
      input$tipo_actor_filtro else c("manual", "auto")
    ph_tipos <- paste(sprintf("$%d", seq(4L, length.out = length(tipos))), collapse = ", ")
    tryCatch({
      r <- dbGetQuery(pool, paste0("
        SELECT actor, sentimiento, SUM(n)::integer AS n
        FROM actores_sentimiento
        WHERE fuente = $1 AND fecha >= $2 AND fecha <= $3 AND tipo IN (", ph_tipos, ")
        GROUP BY actor, sentimiento
        ORDER BY actor, sentimiento
      "), params = c(list(input$medio_actor_sentimiento, start, f$end), as.list(tipos)))
      if (nrow(r) > 0L) r$n <- as.integer(as.numeric(r$n))
      r
    },
    error = function(e) data.frame(actor = character(), sentimiento = character(), n = integer()))
  })

  output$grafico_sentimiento_por_actor <- renderPlotly({
    d <- sentimiento_por_actor()
    sin_datos_msg <- function(msg) {
      plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(text = msg, x = 0.5, y = 0.5,
          xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 14, color = "#6c757d")) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE)
    }
    if (nrow(d) == 0L) {
      return(sin_datos_msg("Sin datos. Ejecutar run_actores_sentimiento.R primero."))
    }

    # ── Proporciones por actor ────────────────────────────────────────────────
    totales <- aggregate(n ~ actor, data = d, FUN = sum)
    names(totales)[2] <- "total"
    d <- merge(d, totales, by = "actor")
    d$pct <- round(100 * d$n / d$total, 1)

    # Pivot a wide (positivo, negativo)
    pos_d <- d[d$sentimiento == "positivo", c("actor", "pct", "n")]
    neg_d <- d[d$sentimiento == "negativo", c("actor", "pct", "n")]
    names(pos_d)[2:3] <- c("pct_pos", "n_pos")
    names(neg_d)[2:3] <- c("pct_neg", "n_neg")
    wide <- merge(totales, pos_d, by = "actor", all.x = TRUE)
    wide <- merge(wide, neg_d, by = "actor", all.x = TRUE)
    for (col in c("pct_pos", "n_pos", "pct_neg", "n_neg")) {
      wide[[col]][is.na(wide[[col]])] <- 0
    }

    # Ordenar por sentimiento neto (más positivo arriba)
    wide$net <- wide$pct_pos - wide$pct_neg
    wide <- wide[order(wide$net), ]
    wide$actor <- factor(wide$actor, levels = wide$actor)

    # Etiquetas: solo mostrar si barra >= 8 %
    wide$label_pos <- ifelse(wide$pct_pos >= 8, paste0(wide$pct_pos, "%"), "")
    wide$label_neg <- ifelse(wide$pct_neg >= 8, paste0(wide$pct_neg, "%"), "")

    # ── Gráfico divergente ────────────────────────────────────────────────────
    plot_ly(wide) %>%
      add_trace(
        y = ~actor, x = ~pct_pos,
        type = "bar", orientation = "h",
        name = "Positivo",
        marker = list(color = "#27ae60", line = list(width = 0)),
        text = ~label_pos,
        textposition = "inside",
        insidetextanchor = "middle",
        textfont = list(color = "white", size = 11, family = "Arial"),
        hovertemplate = "<b>%{y}</b><br>Positivo: %{x:.1f}%<extra></extra>"
      ) %>%
      add_trace(
        y = ~actor, x = ~-pct_neg,
        type = "bar", orientation = "h",
        name = "Negativo",
        marker = list(color = "#e74c3c", line = list(width = 0)),
        text = ~label_neg,
        textposition = "inside",
        insidetextanchor = "middle",
        textfont = list(color = "white", size = 11, family = "Arial"),
        customdata = ~pct_neg,
        hovertemplate = "<b>%{y}</b><br>Negativo: %{customdata:.1f}%<extra></extra>"
      ) %>%
      layout(
        barmode       = "overlay",
        xaxis         = list(
          title       = list(text = "\u2190 Negativo  |  Positivo \u2192", font = list(size = 12)),
          ticksuffix  = "%",
          tickvals    = c(-100, -75, -50, -25, 0, 25, 50, 75, 100),
          ticktext    = c("100%", "75%", "50%", "25%", "0", "25%", "50%", "75%", "100%"),
          zeroline    = TRUE, zerolinecolor = "#333333", zerolinewidth = 2,
          range       = c(-105, 105),
          gridcolor   = "#eeeeee",
          automargin  = TRUE
        ),
        yaxis         = list(
          title       = "",
          automargin  = TRUE,
          tickfont    = list(size = 12)
        ),
        legend        = list(orientation = "h", x = 0.5, xanchor = "center", y = -0.08, yanchor = "top",
                             traceorder = "normal",
                             font = list(size = 10, family = "Arial, sans-serif"),
                             tracegroupgap = 0),
        plot_bgcolor  = "white",
        paper_bgcolor = "white",
        margin        = list(l = 10, r = 20, t = 20, b = 60)
      ) %>%
      config(displayModeBar = FALSE)
  })
