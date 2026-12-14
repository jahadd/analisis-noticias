  output$mas_informacion_contenido <- renderUI({
    # Total de noticias calculado de la BD (redondeado hacia abajo a 0.1M) para que la
    # cifra mostrada nunca quede obsoleta; fallback estático si la consulta falla.
    # Acotado a FECHA_DESDE_DASHBOARD: la tabla noticias tiene scraping crudo de
    # Bastián Olea desde antes de eso, pero el análisis del dashboard (y el resto
    # de sus textos) solo cubre desde ahí -- mostrar el mínimo real de la tabla
    # (2007) contradeciría al resto de la pestaña.
    corpus_txt <- tryCatch({
      r <- DBI::dbGetQuery(get_pool(),
        "SELECT COUNT(*)::float8 AS n, EXTRACT(YEAR FROM MIN(fecha))::int AS y FROM noticias WHERE fecha >= $1",
        params = list(FECHA_DESDE_DASHBOARD))
      sprintf(tr("info.corpus.text"), format(floor(r$n / 1e5) / 10, decimal.mark = ","), r$y)
    }, error = function(e) tr("info.corpus.fallback"))
    repo_prensa   <- "https://github.com/bastianolea/prensa_chile"
    repo_analisis <- "https://github.com/jahadd/analisis-noticias"

    win <- function(title, icon = "\U0001f4c4", ...) {
      tags$div(class = "mi-w95-win",
        tags$div(class = "mi-w95-titlebar", tags$span(icon), tags$span(title)),
        tags$div(class = "mi-w95-body", ...)
      )
    }
    win_credit <- function(title, icon = "\U0001f4c4", ...) {
      tags$div(class = "mi-w95-win",
        tags$div(class = "mi-w95-titlebar mi-w95-titlebar-credit", tags$span(icon), tags$span(title)),
        tags$div(class = "mi-w95-body", ...)
      )
    }

    chip <- function(n, tipo = "") tags$span(class = paste("mi-w95-chip", tipo), n)

    feat <- function(title, desc) {
      tags$div(class = "mi-w95-feature",
        tags$span(class = "mi-w95-feature-bullet", ">"),
        tags$div(tags$strong(title), tags$br(), tags$span(style="color:#333;", desc))
      )
    }

    step <- function(n, title, desc) {
      tags$div(class = "mi-w95-step",
        tags$div(class = "mi-w95-step-num", n),
        tags$div(tags$strong(title), tags$span(style="color:#333;", paste0(" — ", desc)))
      )
    }

    tags$div(class = "mi-w95",

      # ── Barra de título principal ──────────────────────────────────────────
      win(paste0("\U0001f4f0  ", tr("info.title.main")), icon = "",
        tags$div(style = "display:flex; align-items:center; justify-content:space-between; flex-wrap:wrap; gap:8px;",
          tags$div(
            tags$p(style="font-size:22px; margin:0 0 6px 0;",
              tr("info.subtitle")),
            tags$div(class = "mi-w95-badges",
              tags$span(class = "mi-w95-badge", tr("info.badge.years")),
              tags$span(class = "mi-w95-badge", tr("info.badge.media_count")),
              tags$span(class = "mi-w95-badge mi-w95-blink", tr("info.badge.online"))
            )
          )
        )
      ),

      # ── CRÉDITOS ────────────────────────────────────────────────────────────
      win_credit(tr("info.credits.title"), icon = "\u2605",
        tags$p(style="font-size:21px; margin-bottom:8px;",
          tags$strong(tr("info.credits.data_label")),
          tags$a(href = repo_prensa, target = "_blank", rel = "noopener",
            "prensa_chile"),
          sprintf(tr("info.credits.data_suffix"), corpus_txt)
        ),
        tags$p(style="font-size:21px; margin:0;",
          tags$strong(tr("info.credits.pipeline_label")),
          tags$a(href = repo_analisis, target = "_blank", rel = "noopener",
            "analisis-noticias"),
          tr("info.credits.pipeline_suffix")
        )
      ),

      # ── Dos columnas: ¿Qué es? + ¿Qué puedo hacer? ─────────────────────────
      tags$div(class = "mi-w95-grid",

        win(tr("info.what_is.title"), icon = "\u2139",
          tags$p(tr("info.what_is.p1")),
          tags$p(tr("info.what_is.p2")),
          tags$p(tr("info.what_is.p3"))
        ),

        win(tr("info.what_can.title"), icon = "\u2756",
          feat(tr("info.feat.trends.title"), tr("info.feat.trends.desc")),
          feat(tr("info.feat.compare.title"), tr("info.feat.compare.desc")),
          feat(tr("info.feat.search.title"), tr("info.feat.search.desc")),
          feat(tr("info.feat.explore.title"), tr("info.feat.explore.desc")),
          feat(tr("info.feat.volume.title"), tr("info.feat.volume.desc"))
        )
      ),

      # ── Fuentes cubiertas (ancho completo) ──────────────────────────────────
      win(tr("info.sources.title"), icon = "\U0001f4f0",
        tags$div(class = "mi-w95-group-label", paste0("\u25ba  ", tr("info.sources.tv"))),
        tags$div(class = "mi-w95-chips",
          chip("24horas", "mi-w95-chip-tv"), chip("CHV Noticias", "mi-w95-chip-tv"),
          chip("CNN Chile", "mi-w95-chip-tv"), chip("Meganoticias", "mi-w95-chip-tv"),
          chip("T13", "mi-w95-chip-tv")
        ),
        tags$div(class = "mi-w95-group-label", paste0("\u25ba  ", tr("info.sources.radio"))),
        tags$div(class = "mi-w95-chips",
          chip("ADN Radio", "mi-w95-chip-radio"), chip("Agricultura", "mi-w95-chip-radio"),
          chip("Cooperativa", "mi-w95-chip-radio"), chip("Radio Uchile", "mi-w95-chip-radio")
        ),
        tags$div(class = "mi-w95-group-label", paste0("\u25ba  ", tr("info.sources.print"))),
        tags$div(class = "mi-w95-chips",
          chip("Diario Financiero", "mi-w95-chip-print"), chip("El Siglo", "mi-w95-chip-print"),
          chip("Emol", "mi-w95-chip-print"), chip("La Cuarta", "mi-w95-chip-print"),
          chip("La Nación", "mi-w95-chip-print"), chip("La Tercera", "mi-w95-chip-print"),
          chip("Publimetro", "mi-w95-chip-print")
        ),
        tags$div(class = "mi-w95-group-label", paste0("\u25ba  ", tr("info.sources.digital"))),
        tags$div(class = "mi-w95-chips",
          chip("Bío Bío", "mi-w95-chip-dig"), chip("CIPER", "mi-w95-chip-dig"),
          chip("El Ciudadano", "mi-w95-chip-dig"), chip("El Desconcierto", "mi-w95-chip-dig"),
          chip("El Dinamo", "mi-w95-chip-dig"), chip("El Mostrador", "mi-w95-chip-dig"),
          chip("Exante", "mi-w95-chip-dig"), chip("Izquierda Diario", "mi-w95-chip-dig"),
          chip("La Hora", "mi-w95-chip-dig"), chip("Quinto Poder", "mi-w95-chip-dig"),
          chip("RedGol", "mi-w95-chip-dig"), chip("The Clinic", "mi-w95-chip-dig")
        )
      ),

      # ── Cómo funciona (ancho completo) ──────────────────────────────────────
      win(tr("info.how.title"), icon = "\u2699",
        tags$div(class = "mi-w95-grid",
          tags$div(
            step("1", tr("info.how.step1.title"), tr("info.how.step1.desc")),
            step("2", tr("info.how.step2.title"), tr("info.how.step2.desc"))
          ),
          tags$div(
            step("3", tr("info.how.step3.title"), tr("info.how.step3.desc")),
            step("4", tr("info.how.step4.title"), tr("info.how.step4.desc"))
          )
        )
      ),

      # ── Barra de estado footer ───────────────────────────────────────────────
      tags$div(class = "mi-w95-statusbar",
        tags$a(href = repo_prensa,   target = "_blank", rel = "noopener", tr("info.footer.data")),
        tags$span("|"),
        tags$a(href = repo_analisis, target = "_blank", rel = "noopener", tr("info.footer.pipeline")),
        tags$span(tr("info.footer.license"))
      )
    )
  })
