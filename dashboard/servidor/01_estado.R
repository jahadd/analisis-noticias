
  # Idioma en caliente: input$babel_lang lo fija el shim JS (postMessage /
  # localStorage / click en el switcher). El primer valor coincide con el
  # que ya se uso para el primer render (cookie, ver ui <- function(request)),
  # asi que no hay parpadeo al conectar.
  current_lang <- reactive({
    lang <- input$babel_lang
    if (is.null(lang) || !(lang %in% c("es", "en"))) "es" else lang
  })
  tr <- function(key) i18n_tr(key, current_lang())

  # ---- Base caída (funciones/base_datos.R) ----
  # base_ok es FALSE mientras PostgreSQL no responde: arriba se muestra el
  # aviso y consultar() termina en silencio, sin el error rojo de Shiny.
  base_ok <- reactiveVal(!VIGILANTE_BASE$caida())
  # Solo las salidas que quedaron sin datos por la caída dependen de base_ok:
  # se recalculan solas cuando la base vuelve, y una caída no recalcula las
  # que ya tenían datos. Fuera de un contexto reactivo no hay nada que
  # registrar (leer un reactiveVal ahí es un error).
  depender_de_base <- function() invisible(tryCatch(base_ok(), error = function(e) NULL))

  observe({
    if (base_ok()) return()
    invalidateLater(VIGILANTE_BASE$intervalo * 1000)
    if (VIGILANTE_BASE$comprobar()) base_ok(TRUE)
  })

  output$aviso_base <- renderUI({
    if (base_ok()) return(NULL)
    aviso_base_caida(tr)
  })

  # Lecturas: pasan por la caché compartida entre sesiones (funciones/cache.R).
  # El pool se pide en cada consulta (get_pool): si no se pudo crear al
  # arrancar, se vuelve a intentar.
  # Con la base caída, lo que ya está en la caché se sigue mostrando y lo que
  # no, espera en silencio sin volver a intentar.
  consultar <- function(sql, params = NULL) {
    consulta_protegida(function() {
      consulta_con_cache(CACHE_CONSULTAS, sql, params, function(sql, params) {
        if (!isolate(base_ok())) {
          depender_de_base()
          req(FALSE)
        }
        pool <- get_pool()
        if (is.null(params)) dbGetQuery(pool, sql) else dbGetQuery(pool, sql, params = params)
      })
    }, VIGILANTE_BASE, al_caer = function() {
      base_ok(FALSE)
      depender_de_base()
    })
  }

  # ---- Instrumentación de interacciones (pestaña Admin del sitio Flask) ----
  # Un INSERT liviano por evento en `noticias_interacciones`
  # (migrations/noticias/0003_interacciones.sql) -- nunca debe poder romper
  # el dashboard si la BD tiene un hipo. Los sliders y el buscador de texto van con debounce()
  # (no existía antes en este archivo, pero shiny ya está cargado) para no
  # escribir una fila por cada pixel arrastrado o cada tecla.
  # Topes de tamaño y frecuencia: funciones/telemetria.R.
  limite_telemetria_sesion <- nuevo_limitador(TELEMETRIA_MAX_SESION_MINUTO, 60,
                                              max_total = TELEMETRIA_MAX_SESION_TOTAL)
  aviso_limite_telemetria <- FALSE
  log_interaccion <- function(tipo, valor) {
    # Con la base caída no se intenta: cada intento podría esperar
    # PG_CONNECT_TIMEOUT segundos.
    if (!isolate(base_ok())) return(invisible(NULL))
    if (!admitir_evento(limite_telemetria_sesion, LIMITE_TELEMETRIA_PROCESO)) {
      if (!aviso_limite_telemetria) {
        message("[interacciones] tope de eventos alcanzado; se descartan eventos de esta sesión")
        aviso_limite_telemetria <<- TRUE
      }
      return(invisible(NULL))
    }
    tryCatch(
      dbExecute(get_pool_telemetria(), "INSERT INTO noticias_interacciones (tipo, valor) VALUES ($1, $2)",
                params = list(substr(tipo, 1L, TELEMETRIA_MAX_TIPO), telemetria_valor(valor))),
      error = function(e) message("[interacciones] ", tipo, ": ", e$message)
    )
  }

  observeEvent(input$tabs, log_interaccion("cambio_pestana", input$tabs), ignoreInit = TRUE)
  observeEvent(input$tabs_medios, log_interaccion("cambio_subpestana_medios", input$tabs_medios), ignoreInit = TRUE)

  # También lo usan las consultas de la tabla de noticias (regex ~* sobre
  # titulares), para no lanzar una consulta por cada tecla.
  busqueda_titulo_debounced <- debounce(reactive(input$busqueda_titulo), millis = 1500)
  observeEvent(busqueda_titulo_debounced(), {
    v <- trimws(busqueda_titulo_debounced())
    if (nzchar(v)) log_interaccion("busqueda_titulo", v)
  }, ignoreInit = TRUE)

  observeEvent(input$filtro_medio_noticias, {
    if (!identical(input$filtro_medio_noticias, "todos")) log_interaccion("filtro_medio_tendencias", input$filtro_medio_noticias)
  }, ignoreInit = TRUE)
  observeEvent(input$medio_terminos_seleccionado, log_interaccion("filtro_medio_medios", input$medio_terminos_seleccionado), ignoreInit = TRUE)
  observeEvent(input$sent_filtro_medio, {
    if (!identical(input$sent_filtro_medio, "todos")) log_interaccion("filtro_medio_sentimiento", input$sent_filtro_medio)
  }, ignoreInit = TRUE)
  observeEvent(input$sent_bar_click, {
    if (!identical(input$sent_bar_click, "__clear__")) log_interaccion("click_sentimiento", input$sent_bar_click)
  }, ignoreInit = TRUE)

  observeEvent(input$medio_evolucion_concepto, log_interaccion("red_palabras_medio", input$medio_evolucion_concepto), ignoreInit = TRUE)
  observeEvent(input$fuente_red, log_interaccion("red_palabras_fuente", input$fuente_red), ignoreInit = TRUE)

  umbral_coocurrencia_debounced <- debounce(reactive(input$umbral_coocurrencia), millis = 800)
  observeEvent(umbral_coocurrencia_debounced(), log_interaccion("red_palabras_umbral_coocurrencia", umbral_coocurrencia_debounced()), ignoreInit = TRUE)
  max_nodos_red_debounced <- debounce(reactive(input$max_nodos_red), millis = 800)
  observeEvent(max_nodos_red_debounced(), log_interaccion("red_palabras_max_nodos", max_nodos_red_debounced()), ignoreInit = TRUE)
  umbral_semantico_debounced <- debounce(reactive(input$umbral_semantico), millis = 800)
  observeEvent(umbral_semantico_debounced(), log_interaccion("red_palabras_umbral_semantico", umbral_semantico_debounced()), ignoreInit = TRUE)

  observeEvent(input$termo_añadir_evol, log_interaccion("termino_agregado_evolucion", input$termo_añadir_evol), ignoreInit = TRUE)
  observeEvent(input$termo_añadir_medios, log_interaccion("termino_agregado_medios", input$termo_añadir_medios), ignoreInit = TRUE)

  rag_store <- tryCatch({
    if (requireNamespace("ragnar", quietly = TRUE) && file.exists("../datos/noticias_rag.duckdb")) {
      ragnar::ragnar_store_connect(
        location  = "../datos/noticias_rag.duckdb",
        read_only = TRUE
      )
    } else NULL
  }, error = function(e) NULL)

  store_disponible <- reactive({ !is.null(rag_store) })

  # Stopwords centralizadas (stopwords.R se carga una vez en app.R)
  STOPWORDS_GRAFICOS <- STOPWORDS

  # Presets de fechas
  aplicar_preset_fechas <- function(n_dias) {
    limite_fin <- Sys.Date()
    rango_actual <- isolate(input$fechas)
    if (length(rango_actual) >= 2) {
      fin_actual <- suppressWarnings(as.Date(rango_actual[2]))
      if (!is.na(fin_actual)) limite_fin <- fin_actual
    }
    fecha_fin <- limite_fin
    fecha_inicio <- max(as.Date("2018-01-01"), fecha_fin - (n_dias - 1))
    updateDateRangeInput(
      session, "fechas",
      start = fecha_inicio,
      end = fecha_fin,
      min = as.Date("2018-01-01"),
      max = limite_fin
    )
    # Fallback explícito para forzar ambos campos en el cliente.
    session$sendInputMessage("fechas", list(
      value = c(as.character(fecha_inicio), as.character(fecha_fin))
    ))
  }
  observeEvent(input$preset_7, {
    aplicar_preset_fechas(7)
  })
  observeEvent(input$preset_30, {
    aplicar_preset_fechas(30)
  })
  observeEvent(input$preset_365, {
    aplicar_preset_fechas(365)
  })

  palabras_excluidas_custom <- reactiveVal(character(0))

  observeEvent(input$btn_excluir_aplicar, {
    raw <- trimws(if (is.null(input$palabras_excluir)) "" else input$palabras_excluir)
    if (!nzchar(raw)) return()
    nuevas <- unique(tolower(trimws(strsplit(raw, ",")[[1]])))
    nuevas <- nuevas[nzchar(nuevas)]
    palabras_excluidas_custom(unique(c(palabras_excluidas_custom(), nuevas)))
  })

  observeEvent(input$btn_excluir_limpiar, {
    palabras_excluidas_custom(character(0))
  })

  output$palabras_excluidas_chips <- renderUI({
    words <- palabras_excluidas_custom()
    if (length(words) == 0) return(NULL)
    tags$div(style = "margin-top: 6px; display: flex; flex-wrap: wrap; gap: 4px;",
      lapply(words, function(w) {
        tags$span(style = "background: #e9ecef; border-radius: 4px; padding: 2px 8px; font-size: 0.85em;", w)
      })
    )
  })

  all_stopwords <- reactive({
    unique(c(STOPWORDS_GRAFICOS, palabras_excluidas_custom()))
  })


  output$slider_semantico_red_ui <- renderUI({
    if (!store_disponible()) return(NULL)
    sliderInput("umbral_semantico", tr("media.network.slider.semantic_similarity"),
                min = 0.5, max = 0.95, value = 0.80, step = 0.05)
  })

  tabla_config <- reactive({
    f <- fechas()
    usa_mensual <- as.numeric(difftime(f$end, f$start, units = "days")) > 180
    list(
      tabla      = if (usa_mensual) "mv_terminos_mensuales"          else "titulos_terminos_diarios",
      col_t      = "termino", col_f = "frecuencia", filtro_tipo = "",
      tiene_pm   = TRUE,
      tabla_pm   = if (usa_mensual) "mv_terminos_por_medio_mensuales" else "titulos_terminos_por_medio",
      col_t_pm   = "termino", col_f_pm = "frecuencia", filtro_tipo_pm = ""
    )
  })

  # Reverse lookup: canonical lema → variants that map to it (for showing chips in search)
  LEMAS_INVERSO <- local({
    lemas_vec <- c(
      "delincuente" = "delincuencia", "delincuentes" = "delincuencia",
      "criminal" = "crimen", "criminales" = "crimen",
      "corrupto" = "corrupción", "corruptos" = "corrupción",
      "corrupta" = "corrupción", "corruptas" = "corrupción",
      "migrante" = "migración", "migrantes" = "migración",
      "migratorio" = "migración", "migratoria" = "migración",
      "económico" = "economía", "económica" = "economía",
      "económicos" = "economía", "económicas" = "economía",
      "manifestante" = "manifestación", "manifestantes" = "manifestación",
      "protestas" = "protesta",
      "constituyente" = "constitución", "constituyentes" = "constitución",
      "constitucional" = "constitución",
      "pensionado" = "pensión", "pensionados" = "pensión",
      "pensionada" = "pensión", "pensionadas" = "pensión",
      "violento" = "violencia", "violenta" = "violencia",
      "violentos" = "violencia", "violentas" = "violencia",
      "elecciones" = "elección", "electoral" = "elección", "electorales" = "elección",
      "sanitario" = "salud", "sanitaria" = "salud",
      "sanitarios" = "salud", "sanitarias" = "salud",
      "educativo" = "educación", "educativa" = "educación",
      "educativos" = "educación", "educativas" = "educación",
      "terremoto" = "sismo", "terremotos" = "sismo", "sismos" = "sismo"
    )
    inv <- list()
    for (variante in names(lemas_vec)) {
      canon <- lemas_vec[[variante]]
      inv[[canon]] <- c(inv[[canon]], variante)
    }
    inv
  })

  # por_ano: > 2 años → vista año a año; ≤ 2 años → vista mes a mes
  fechas <- reactive({
    req(input$fechas)
    start <- leer_fecha(input$fechas[1])
    end   <- leer_fecha(input$fechas[2])
    req(!is.na(start), !is.na(end))
    anos  <- as.numeric(difftime(end, start, units = "days")) / 365.25
    list(start = start, end = end, anos = anos, por_ano = anos > 2)
  })

  # gran_tiempo(f) está en funciones/formato.R.
