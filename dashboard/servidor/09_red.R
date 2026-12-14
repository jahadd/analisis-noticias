  # ---- Red centrada en palabras elegidas ----
  # La tabla titulos_coocurrencia guarda los términos tal como aparecen en el
  # titular (minúsculas, con compuestos como "Colo Colo"), sin el paso a
  # nombre canónico ni a lema que sí tiene la barra común. Por eso cada
  # palabra elegida se busca por todas sus variantes, sin distinguir tildes
  # (variantes_termino / alias_plano en terminos_alias.R), y en el gráfico
  # esas variantes se juntan bajo la palabra elegida.
  SQL_PLANO <- function(col) sprintf(
    "lower(translate(%s, 'áéíóúüàèìòùäëïöÁÉÍÓÚÜ', 'aeiouuaeiouaeioaeiouu'))", col)

  red_foco <- reactive({
    x <- input$red_foco
    x <- unique(trimws(x[!is.na(x)]))
    x[nzchar(x)]
  })

  # Opciones del selector: términos más frecuentes del medio, más lo ya elegido.
  red_opciones <- reactiveVal(character(0))
  observe({
    req(input$fuente_red)
    f <- fechas()
    top <- tryCatch(dbGetQuery(pool, "
      SELECT t, SUM(n) AS total FROM (
        SELECT termino_a AS t, n FROM titulos_coocurrencia
          WHERE fuente = $1 AND fecha BETWEEN $2 AND $3
        UNION ALL
        SELECT termino_b, n FROM titulos_coocurrencia
          WHERE fuente = $1 AND fecha BETWEEN $2 AND $3
      ) x GROUP BY t ORDER BY total DESC LIMIT 300",
      params = list(input$fuente_red, f$start, f$end))$t, error = function(e) character(0))
    sel <- isolate(red_foco())
    top <- setdiff(top, all_stopwords())
    red_opciones(top)
    updateSelectizeInput(session, "red_foco", choices = unique(c(sel, top)), selected = sel, server = TRUE)
  })

  # Atajo para traer las palabras de la barra común.
  output$red_foco_barra_ui <- renderUI({
    barra <- seleccion_compartida()
    if (is.null(barra) || length(barra) == 0L) return(NULL)
    if (all(barra %in% red_foco())) return(NULL)
    actionLink("red_usar_barra", paste0(tr("media.network.focus.use_bar"), " ", paste(barra, collapse = ", ")))
  })
  red_agregar_foco <- function(palabras) {
    sel <- unique(c(isolate(red_foco()), palabras))
    updateSelectizeInput(session, "red_foco", choices = unique(c(sel, isolate(red_opciones()))),
                         selected = sel, server = TRUE)
  }
  observeEvent(input$red_usar_barra, red_agregar_foco(isolate(seleccion_compartida())))
  # Clic en una palabra de la red: se agrega como palabra elegida.
  # suppressWarnings: antes del primer dibujo de la red, plotly avisa que la
  # fuente "red_palabras" aún no está registrada.
  observeEvent(suppressWarnings(event_data("plotly_click", source = "red_palabras")), {
    ev <- suppressWarnings(event_data("plotly_click", source = "red_palabras"))
    k <- ev$key
    if (is.null(k) || length(k) == 0L || is.na(k[[1]]) || !nzchar(k[[1]])) return()
    red_agregar_foco(as.character(k[[1]]))
  })

  # Vecinos de las palabras elegidas en el medio: aristas palabra-vecino y,
  # para que se vea la estructura, también las aristas entre vecinos.
  coocurrencia_red_foco <- function(foco, f, sw) {
    planos <- unique(alias_plano(unlist(lapply(foco, variantes_termino), use.names = FALSE)))
    base_params <- list(input$fuente_red, f$start, f$end,
                        as.integer(input$umbral_coocurrencia), as.integer(input$max_nodos_red))
    ph_foco <- paste(sprintf("$%d", seq(6L, length.out = length(planos))), collapse = ", ")
    ph_sw <- paste(sprintf("$%d", seq(6L + length(planos), length.out = length(sw))), collapse = ", ")
    pa <- SQL_PLANO("termino_a"); pb <- SQL_PLANO("termino_b")
    q <- paste0("
      WITH sw_list(w) AS (SELECT unnest(ARRAY[", ph_sw, "]::text[])),
      foco(t) AS (SELECT unnest(ARRAY[", ph_foco, "]::text[])),
      base AS (
        SELECT termino_a, termino_b, n,
               ", pa, " IN (SELECT t FROM foco) AS a_foco,
               ", pb, " IN (SELECT t FROM foco) AS b_foco
        FROM titulos_coocurrencia
        WHERE fuente = $1 AND fecha BETWEEN $2 AND $3
          AND termino_a NOT IN (SELECT w FROM sw_list)
          AND termino_b NOT IN (SELECT w FROM sw_list)
      ),
      ego AS (
        SELECT termino_a, termino_b, bool_or(a_foco) AS a_foco, bool_or(b_foco) AS b_foco, SUM(n) AS peso
        FROM base WHERE a_foco OR b_foco
        GROUP BY termino_a, termino_b
      ),
      vecinos AS (
        SELECT t FROM (
          SELECT termino_b AS t, peso FROM ego WHERE a_foco AND NOT b_foco
          UNION ALL
          SELECT termino_a, peso FROM ego WHERE b_foco AND NOT a_foco
        ) x GROUP BY t ORDER BY SUM(peso) DESC LIMIT $5
      )
      SELECT termino_a, termino_b, peso FROM ego
      WHERE (a_foco OR termino_a IN (SELECT t FROM vecinos))
        AND (b_foco OR termino_b IN (SELECT t FROM vecinos))
      UNION ALL
      SELECT * FROM (
        SELECT b.termino_a, b.termino_b, SUM(b.n) AS peso
        FROM base b
        JOIN vecinos va ON va.t = b.termino_a
        JOIN vecinos vb ON vb.t = b.termino_b
        GROUP BY b.termino_a, b.termino_b
        HAVING SUM(b.n) >= $4
        ORDER BY peso DESC
        LIMIT 400
      ) entre_vecinos
    ")
    d <- tryCatch(
      dbGetQuery(pool, q, params = c(base_params, as.list(planos), as.list(sw))),
      error = function(e) data.frame(termino_a = character(), termino_b = character(), peso = integer()))
    if (nrow(d) == 0L) return(d)
    d$peso <- as.numeric(d$peso)
    # Juntar las variantes de cada palabra elegida bajo esa palabra.
    etiqueta <- function(x) {
      px <- alias_plano(x)
      for (w in foco) {
        hit <- px %in% alias_plano(variantes_termino(w))
        x[hit] <- w
      }
      x
    }
    a <- etiqueta(d$termino_a); b <- etiqueta(d$termino_b)
    d <- data.frame(termino_a = pmin(a, b), termino_b = pmax(a, b), peso = d$peso, stringsAsFactors = FALSE)
    d <- d[d$termino_a != d$termino_b, , drop = FALSE]
    if (nrow(d) == 0L) return(d)
    d <- aggregate(peso ~ termino_a + termino_b, data = d, FUN = sum)
    # El mínimo de co-ocurrencias se aplica después de juntar variantes
    # ("tohá" + "toha"), para no perder aristas repartidas entre ellas.
    d[d$peso >= as.integer(input$umbral_coocurrencia), , drop = FALSE]
  }

  # Reactivo: datos de la red de co-ocurrencia
  coocurrencia_red <- reactive({
    req(input$fuente_red, input$umbral_coocurrencia, input$max_nodos_red)
    f <- fechas()
    sw <- all_stopwords()
    foco <- red_foco()
    if (length(foco) > 0L) return(coocurrencia_red_foco(foco, f, sw))
    ph_sw <- paste(sprintf("$%d", seq(6L, length.out = length(sw))), collapse = ", ")
    q <- paste0("
      WITH sw_list(w) AS (SELECT unnest(ARRAY[", ph_sw, "]::text[])),
      top_terminos AS (
        SELECT termino_a AS t FROM titulos_coocurrencia
          WHERE fuente = $1 AND fecha BETWEEN $2 AND $3
          AND termino_a NOT IN (SELECT w FROM sw_list)
          AND termino_b NOT IN (SELECT w FROM sw_list)
        UNION ALL
        SELECT termino_b FROM titulos_coocurrencia
          WHERE fuente = $1 AND fecha BETWEEN $2 AND $3
          AND termino_a NOT IN (SELECT w FROM sw_list)
          AND termino_b NOT IN (SELECT w FROM sw_list)
      ),
      nodos_top AS (
        SELECT t, COUNT(*) AS freq FROM top_terminos GROUP BY t ORDER BY freq DESC LIMIT $5
      )
      SELECT tc.termino_a, tc.termino_b, SUM(tc.n) AS peso
      FROM titulos_coocurrencia tc
      JOIN nodos_top na ON na.t = tc.termino_a
      JOIN nodos_top nb ON nb.t = tc.termino_b
      WHERE tc.fuente = $1 AND tc.fecha BETWEEN $2 AND $3
      AND tc.termino_a NOT IN (SELECT w FROM sw_list)
      AND tc.termino_b NOT IN (SELECT w FROM sw_list)
      GROUP BY tc.termino_a, tc.termino_b
      HAVING SUM(tc.n) >= $4
      ORDER BY peso DESC
      LIMIT 500
    ")
    tryCatch(
      dbGetQuery(pool, q, params = c(
        list(input$fuente_red, f$start, f$end,
             as.integer(input$umbral_coocurrencia),
             as.integer(input$max_nodos_red)),
        as.list(sw)
      )),
      error = function(e) data.frame(termino_a = character(), termino_b = character(), peso = integer())
    )
  })

  output$red_coocurrencia_plotly <- renderPlotly({
    datos <- coocurrencia_red()
    if (nrow(datos) == 0L) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(
          text = tr("media.network.no_data"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 14)
        ) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    if (!requireNamespace("igraph", quietly = TRUE)) {
      return(plot_ly(type = "scatter", mode = "markers") %>%
        add_annotations(
          text = tr("media.network.missing_igraph"),
          x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
          font = list(size = 14)
        ) %>%
        layout(xaxis = list(showticklabels = FALSE), yaxis = list(showticklabels = FALSE)) %>%
        config(displayModeBar = FALSE))
    }
    PALETA_COMUNIDADES <- c(
      "#e74c3c", "#3498db", "#2ecc71", "#f39c12", "#9b59b6",
      "#1abc9c", "#e67e22", "#e91e63", "#00bcd4", "#8bc34a",
      "#d35400", "#795548", "#607d8b", "#673ab7", "#ff9800"
    )
    todos_nodos <- unique(c(datos$termino_a, datos$termino_b))
    g <- igraph::graph_from_data_frame(
      datos[, c("termino_a", "termino_b", "peso")],
      directed = FALSE,
      vertices = data.frame(name = todos_nodos, stringsAsFactors = FALSE)
    )
    set.seed(42L)
    coords <- igraph::layout_with_fr(g)
    nodo_ids <- igraph::V(g)$name
    grado <- igraph::degree(g)
    comunidades <- tryCatch(
      igraph::cluster_louvain(g),
      error = function(e) igraph::cluster_walktrap(g)
    )
    membresia <- igraph::membership(comunidades)
    n_com <- max(membresia, 1L)
    edge_x <- numeric(0)
    edge_y <- numeric(0)
    for (k in seq_len(igraph::ecount(g))) {
      ends <- igraph::ends(g, k)
      i1 <- match(ends[1], nodo_ids)
      i2 <- match(ends[2], nodo_ids)
      edge_x <- c(edge_x, coords[i1, 1], coords[i2, 1], NA)
      edge_y <- c(edge_y, coords[i1, 2], coords[i2, 2], NA)
    }
    p <- plot_ly(source = "red_palabras") %>%
      add_trace(
        x = edge_x, y = edge_y,
        type = "scatter", mode = "lines",
        line = list(color = "rgba(160,160,190,0.4)", width = 1),
        hoverinfo = "skip", showlegend = FALSE
      )
    for (com in seq_len(n_com)) {
      idx <- which(membresia == com)
      if (length(idx) == 0L) next
      sz <- 7 + 14 * (grado[idx] / max(grado, 1L))
      color_com <- PALETA_COMUNIDADES[(com - 1L) %% length(PALETA_COMUNIDADES) + 1L]
      p <- p %>% add_trace(
        x = coords[idx, 1], y = coords[idx, 2],
        type = "scatter", mode = "markers+text",
        name = paste0(tr("media.network.legend.group"), " ", com),
        text = nodo_ids[idx],
        textposition = "top center",
        textfont = list(size = 11, color = "#333"),
        marker = list(
          size = sz,
          color = color_com,
          opacity = 0.85,
          line = list(color = "#ffffff", width = 1.5)
        ),
        customdata = grado[idx],
        key = nodo_ids[idx],
        hovertemplate = paste0("<b>%{text}</b><br>", tr("media.network.hover.connections"), "%{customdata}<extra></extra>"),
        showlegend = TRUE
      )
    }
    # Anillo sobre las palabras elegidas
    idx_foco <- which(nodo_ids %in% isolate(red_foco()))
    if (length(idx_foco) > 0L) {
      p <- p %>% add_trace(
        x = coords[idx_foco, 1], y = coords[idx_foco, 2],
        type = "scatter", mode = "markers",
        name = tr("media.network.legend.focus"),
        marker = list(size = 30, color = "rgba(0,0,0,0)", line = list(color = "#0f172a", width = 3)),
        hoverinfo = "skip", showlegend = TRUE
      )
    }
    if (store_disponible() && !is.null(input$umbral_semantico)) {
      emb_fn <- tryCatch(ragnar::embed_ollama(base_url = ollama_base_url, model = "nomic-embed-text"), error = function(e) NULL)
      if (!is.null(emb_fn)) {
        emb_matrix <- tryCatch(emb_fn(nodo_ids), error = function(e) NULL)
        if (!is.null(emb_matrix) && requireNamespace("proxy", quietly = TRUE)) {
          sim_mat <- as.matrix(proxy::simil(emb_matrix, method = "cosine"))
          umbral <- input$umbral_semantico
          pares_existentes <- paste(datos$termino_a, datos$termino_b)
          sem_x <- numeric(0)
          sem_y <- numeric(0)
          for (ia in seq_len(nrow(sim_mat) - 1L)) {
            for (ib in seq(ia + 1L, ncol(sim_mat))) {
              if (sim_mat[ia, ib] >= umbral) {
                par_ab <- paste(nodo_ids[ia], nodo_ids[ib])
                par_ba <- paste(nodo_ids[ib], nodo_ids[ia])
                if (!par_ab %in% pares_existentes && !par_ba %in% pares_existentes) {
                  sem_x <- c(sem_x, coords[ia, 1], coords[ib, 1], NA)
                  sem_y <- c(sem_y, coords[ia, 2], coords[ib, 2], NA)
                }
              }
            }
          }
          if (length(sem_x) > 0L) {
            p <- p %>% add_trace(
              x = sem_x, y = sem_y,
              type = "scatter", mode = "lines",
              name = tr("media.network.legend.semantic"),
              line = list(color = "rgba(13,110,253,0.3)", width = 1.5, dash = "dot"),
              hoverinfo = "skip", showlegend = TRUE
            )
          }
        }
      }
    }
    p %>% layout(
      autosize = TRUE,
      legend = list(
        orientation = "v", x = 0.01, xanchor = "left", y = 0.99, yanchor = "top",
        title = list(text = tr("media.network.legend.communities")),
        bgcolor = "rgba(255,255,255,0.82)", bordercolor = "#e2e8f0", borderwidth = 1,
        font = list(size = 10)
      ),
      xaxis = list(visible = FALSE, showgrid = FALSE, zeroline = FALSE),
      yaxis = list(visible = FALSE, showgrid = FALSE, zeroline = FALSE),
      margin = list(l = 10, r = 10, t = 20, b = 10),
      plot_bgcolor = "#fafafa",
      paper_bgcolor = "#fafafa"
    ) %>%
      config(displayModeBar = FALSE, responsive = TRUE) %>%
      event_register("plotly_click")
  })
