# ------------------------------------------------------------------------------
# UI
# ------------------------------------------------------------------------------
# ui es function(request) (no un fluidPage estatico) para poder leer la
# cookie babelos_lang y acertar el idioma en el primer render — el dashboard
# vive en el mismo origen que el sitio padre (via /shiny/), asi que el
# navegador ya la envia. El cambio de idioma EN CALIENTE (con el dashboard
# ya abierto) lo hace el shim JS de mas abajo via data-i18n, sin depender de
# este primer render.
ui <- function(request) {
lang <- i18n_lang_from_request(request)
fluidPage(
  tags$head(
    tags$title(i18n_tr("page.title", lang)),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Press+Start+2P&family=Inter:wght@400;500;600;700&display=swap"),
    # Idioma con el que el servidor renderizo ESTA pagina (cookie babelos_lang,
    # ver i18n_lang_from_request arriba) — el shim JS de mas abajo lo compara
    # contra el idioma pedido por el usuario para decidir si hace falta recargar.
    tags$script(HTML(paste0(
      "window.__SERVER_LANG__ = '", lang, "';",
      "document.documentElement.setAttribute('lang', '", lang, "');"
    ))),
    tags$script(HTML(UI_JS_SELECCION_E_IDIOMA)),
    tags$style(HTML(UI_CSS)),
    tags$script(HTML(UI_JS_STANDALONE_Y_CARGA))
  ),
  div(style = "padding: 1rem 1rem 0;"),
  div(class = "titulo-row",
    h1(class = "dashboard-title", `data-i18n` = "page.title", i18n_tr("page.title", lang)),
    div(class = "news-language-switcher", role = "group", `aria-label` = i18n_tr("language.label", lang),
      tags$button(type = "button", class = paste("lang-btn", if (lang == "es") "active" else ""), `data-babel-lang` = "es", "ES"),
      tags$button(type = "button", class = paste("lang-btn", if (lang == "en") "active" else ""), `data-babel-lang` = "en", "EN")
    )
  ),
  p(class = "dashboard-subtitle", `data-i18n` = "page.subtitle", i18n_tr("page.subtitle", lang)),
  # Vacío salvo cuando la base de datos no responde (servidor/01_estado.R).
  uiOutput("aviso_base"),
  div(id = "main-layout-wrapper",
    sidebarLayout(
      sidebarPanel(
        width = 3,
        conditionalPanel(
          condition = "input.tabs !== 'mas_info'",
          div(id = "sidebar-filtros-globales", class = "sidebar-seccion",
        tags$label(class = "control-label", `data-i18n` = "sidebar.date_range", i18n_tr("sidebar.date_range", lang)),
        dateRangeInput(
          "fechas",
          label = NULL,
          start = max(Sys.Date() - 365, as.Date("2018-01-01")),
          end = Sys.Date(),
          min = as.Date("2018-01-01"),
          max = Sys.Date(),
          format = "yyyy-mm-dd",
          language = if (lang == "en") "en" else "es",
          separator = i18n_tr("sidebar.date_separator", lang)
        ),
        div(class = "preset-buttons",
          actionButton("preset_7",  i18n_tr("sidebar.preset_7days", lang),  class = "btn-sm"),
          actionButton("preset_30", i18n_tr("sidebar.preset_month", lang),     class = "btn-sm"),
          actionButton("preset_365", i18n_tr("sidebar.preset_year", lang), class = "btn-sm")
        ),
        conditionalPanel(
          condition = "!(input.tabs === 'medios' && input.tabs_medios === 'volumen_datos')",
          div(class = "sidebar-seccion", style = "margin-top: 1rem; padding-top: 1rem; border-top: 1px solid #dee2e6;",
            tags$label(class = "control-label", i18n_tr("sidebar.exclude_words.label", lang)),
            tags$div(class = "form-group",
              tags$input(id = "palabras_excluir", type = "text", class = "form-control",
                placeholder = i18n_tr("sidebar.exclude_words.placeholder", lang), autocomplete = "off", style = "width: 100%;")
            ),
            div(style = "margin-top: 6px; display: flex; gap: 6px;",
              actionButton("btn_excluir_aplicar", i18n_tr("sidebar.exclude_words.apply", lang), class = "btn-sm btn-outline-secondary"),
              actionButton("btn_excluir_limpiar", i18n_tr("sidebar.exclude_words.clear", lang), class = "btn-sm btn-outline-secondary")
            ),
            uiOutput("palabras_excluidas_chips")
          )
        )
          )
        ),
        div(id = "sidebar-tab-filtros",
        conditionalPanel(
          condition = "input.tabs === 'mas_info'",
          div(class = "sidebar-seccion sidebar-insights",
            tags$p(style = "font-size:0.85em; color:#6c757d; padding: 4px 8px;", i18n_tr("mas_info.sidebar.hint", lang))
          )
        ),
        conditionalPanel(
          condition = "input.tabs === 'tendencias' || input.tabs === 'sentimiento'",
        div(class = "sidebar-seccion sidebar-terminos",
          uiOutput("selector_terminos_evol"),
          div(class = "busqueda-termino",
            tags$label(class = "control-label", i18n_tr("trends.sidebar.search_word_label", lang)),
            tags$div(
            class = "form-group",
            tags$input(
              id = "busqueda_termino",
              type = "text",
              class = "form-control",
              placeholder = i18n_tr("trends.sidebar.search_placeholder", lang),
              autocomplete = "off",
              style = "width: 100%;"
            )
          ),
            uiOutput("frecuencia_termino")
          ),
        )
      ),
        conditionalPanel(
          condition = "input.tabs === 'medios' && input.tabs_medios === 'conceptos_por_medio'",
          div(class = "sidebar-seccion sidebar-terminos",
            uiOutput("selector_terminos_medios"),
            div(class = "busqueda-termino",
              tags$label(class = "control-label", i18n_tr("trends.sidebar.search_word_label", lang)),
              tags$div(
                class = "form-group",
                tags$input(
                  id = "busqueda_termino_medios",
                  type = "text",
                  class = "form-control",
                  placeholder = i18n_tr("trends.sidebar.search_placeholder", lang),
                  autocomplete = "off",
                  style = "width: 100%;"
                )
              ),
              uiOutput("frecuencia_termino_medios")
            ),
            div(class = "sidebar-seccion", style = "margin-top: 20rem; padding-top: 1rem; border-top: 1px solid #dee2e6;",
              tags$label(class = "control-label", i18n_tr("media.sidebar.outlet_for_evolution", lang)),
              selectInput("medio_evolucion_concepto", label = NULL, choices = character(0), selected = NULL)
            )
          )
        ),
        conditionalPanel(
          condition = "input.tabs === 'medios' && input.tabs_medios === 'terminos_destacados'",
          div(class = "sidebar-medio-destacados",
            tags$label(class = "control-label", style = "display: block; margin-bottom: 6px; font-weight: 600;", i18n_tr("media.sidebar.choose_outlet", lang)),
            uiOutput("selector_medio_terminos"),
            div(style = "margin-top: 27rem; padding-top: 1rem; border-top: 1px solid #dee2e6;",
              tags$label(class = "control-label", style = "display: block; margin-bottom: 6px; font-weight: 600;", i18n_tr("media.sidebar.terms_in_chart", lang)),
              uiOutput("selector_evol_terminos_medio")
            )
          )
        ),
        conditionalPanel(
          condition = "input.tabs === 'medios' && input.tabs_medios === 'volumen_datos'",
          div(class = "sidebar-medio-destacados",
            div(style = "margin-top: 65rem; padding-top: 1rem; border-top: 1px solid #dee2e6;",
              tags$label(class = "control-label", style = "display: block; margin-bottom: 6px; font-weight: 600;", i18n_tr("media.sidebar.outlets_in_chart", lang)),
              uiOutput("selector_medios_evol_volumen")
            )
          )
        ),
        conditionalPanel(
          condition = "input.tabs === 'medios' && input.tabs_medios === 'red_palabras'",
          div(class = "sidebar-seccion",
            div(class = "form-group",
              tags$label(class = "control-label", i18n_tr("media.chart.axis.outlet", lang)),
              selectInput("fuente_red", label = NULL, choices = character(0), selected = NULL)
            ),
            div(class = "form-group red-foco",
              selectizeInput("red_foco", i18n_tr("media.network.focus.label", lang),
                choices = NULL, multiple = TRUE,
                options = list(create = TRUE, plugins = list("remove_button"),
                               placeholder = i18n_tr("media.network.focus.placeholder", lang))),
              uiOutput("red_foco_barra_ui"),
              tags$p(class = "small-metric", style = "margin:4px 0 0 0;", i18n_tr("media.network.focus.hint", lang))
            ),
            sliderInput("umbral_coocurrencia", i18n_tr("media.sidebar.min_cooccurrence", lang), min = 2L, max = 50L, value = 5L, step = 1L),
            sliderInput("max_nodos_red", i18n_tr("media.sidebar.max_nodes", lang), min = 10L, max = 150L, value = 50L, step = 10L),
            uiOutput("slider_semantico_red_ui")
          )
        )
        )
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        id = "tabs",
        tabPanel(
          i18n_tr("tab.tendencias", lang), value = "tendencias",
          fluidRow(
            column(6, uiOutput("card_terminos_distintos")),
            column(6, uiOutput("card_termino_top"))
          ),
          tags$p(class = "small-metric", uiOutput("texto_volumen")),
          div(class = "chart-card",
            h4(i18n_tr("trends.evolution.title", lang)),
            tags$p(class = "small-metric", i18n_tr("trends.evolution.hint", lang)),
            plotlyOutput("grafico_evolucion", height = "380px")
          ),
          div(class = "chart-card",
            h4(i18n_tr("trends.top_terms.title", lang)),
            plotlyOutput("grafico_top_terminos", height = "520px")
          ),
          div(class = "seccion-ultimas-noticias",
            h4(i18n_tr("trends.recent_news.title", lang)),
            div(style = "display: flex; gap: 8px; align-items: flex-end; margin-bottom: 0.5rem;",
              div(class = "busqueda-noticias", style = "flex: 2; min-width: 0;",
                textInput("busqueda_titulo", label = NULL, placeholder = i18n_tr("search.placeholder_titles", lang), width = "100%")
              ),
              div(class = "busqueda-noticias", style = "flex: 1; min-width: 120px;",
                selectInput("filtro_medio_noticias", label = NULL,
                  choices = setNames("todos", i18n_tr("filter.all_media", lang)), selected = "todos", width = "100%")
              )
            ),
            uiOutput("paginacion_noticias"),
            div(style = "overflow-x: auto; margin-top: 8px;", tableOutput("tabla_noticias")),
            uiOutput("controles_pagina")
          )
        ),
        tabPanel(
          i18n_tr("tab.medios", lang), value = "medios",
          tabsetPanel(id = "tabs_medios",
            tabPanel(
              i18n_tr("tab.conceptos_por_medio", lang), value = "conceptos_por_medio",
              div(class = "chart-card",
                h4(i18n_tr("media.tab.concepts.chart1.title", lang)),
                tags$p(class = "small-metric", i18n_tr("media.tab.concepts.chart1.hint", lang)),
                plotlyOutput("grafico_conceptos_por_medio", height = "600px")
              ),
              div(class = "chart-card",
                h4(i18n_tr("media.tab.concepts.chart2.title", lang)),
                tags$p(class = "small-metric", i18n_tr("media.tab.concepts.chart2.hint", lang)),
                plotlyOutput("grafico_evolucion_concepto_por_medio", height = "420px")
              )
            ),
            tabPanel(
              i18n_tr("tab.terminos_destacados", lang), value = "terminos_destacados",
              div(class = "chart-card",
                h4(i18n_tr("media.tab.top_terms.chart1.title", lang)),
                tags$p(class = "small-metric", i18n_tr("media.tab.top_terms.chart1.hint", lang)),
                plotlyOutput("grafico_terminos_por_medio", height = "500px")
              ),
              div(class = "chart-card",
                h4(i18n_tr("media.tab.top_terms.chart2.title", lang)),
                tags$p(class = "small-metric", i18n_tr("media.tab.top_terms.chart2.hint", lang)),
                plotlyOutput("grafico_evolucion_terminos_por_medio", height = "380px")
              )
            ),
            tabPanel(
              i18n_tr("tab.volumen_datos", lang), value = "volumen_datos",
              div(class = "chart-card",
                h4(i18n_tr("media.tab.volume.chart1.title", lang)),
                tags$p(class = "small-metric", HTML(paste0(
                  i18n_tr("media.tab.volume.chart1.hint.prefix", lang),
                  "<span style='color:#f59e0b; font-weight:700;'>&#9632; ", i18n_tr("media.tab.volume.chart1.hint.yellow", lang), "</span>: ", i18n_tr("media.tab.volume.chart1.hint.yellow_desc", lang), " · ",
                  "<span style='color:#dc2626; font-weight:700;'>&#9632; ", i18n_tr("media.tab.volume.chart1.hint.red", lang), "</span>: ", i18n_tr("media.tab.volume.chart1.hint.red_desc", lang)))),
                plotlyOutput("grafico_por_medio", height = "700px")
              ),
              div(class = "chart-card",
                h4(i18n_tr("media.tab.volume.chart2.title", lang)),
                tags$p(class = "small-metric", i18n_tr("media.tab.volume.chart2.hint", lang)),
                plotlyOutput("grafico_evolucion_volumen_por_medio", height = "420px")
              )
            ),
            tabPanel(
              i18n_tr("tab.red_palabras", lang), value = "red_palabras",
              div(class = "chart-card",
                h4(i18n_tr("media.tab.network.title", lang)),
                tags$p(class = "small-metric", i18n_tr("media.tab.network.hint", lang)),
                plotlyOutput("red_coocurrencia_plotly", width = "100%", height = "640px")
              )
            ),
          )
        ),
        tabPanel(
          i18n_tr("tab.sentimiento", lang), value = "sentimiento",
          # Aviso cuando el rango elegido excede la cobertura del análisis de sentimiento
          uiOutput("sent_aviso_rango"),
          # FILA SUPERIOR — tono neto (card aparte, acento) + distribución con selector de medio
          div(class = "sent-toprow",
            uiOutput("sent_hero_net"),
            div(class = "chart-card sent-distrib-card",
              div(class = "sent-card-head",
                h4(i18n_tr("sent.distribution.title", lang)),
                div(class = "sent-medio busqueda-noticias",
                  tags$span(class = "lbl", i18n_tr("media.chart.axis.outlet", lang)),
                  selectInput("sent_filtro_medio", label = NULL,
                    choices = setNames("todos", i18n_tr("sent.distribution.all_media", lang)), selected = "todos", width = "220px"))
              ),
              uiOutput("sent_barra_periodo")
            )
          ),
          # Evolución en el tiempo, y debajo el ranking de medios (cuando es "Todos")
          uiOutput("sent_bento"),
          # TABLA paginada (10 por página)
          div(class = "chart-card",
            h4(i18n_tr("sent.table.title", lang)),
            tags$p(class = "small-metric", i18n_tr("sent.table.hint", lang)),
            uiOutput("tabla_sent_titulares"),
            div(class = "sent-paginacion", uiOutput("sent_paginacion"))
          ),
          uiOutput("sent_meta")
        ),
        tabPanel(
          i18n_tr("tab.mas_info", lang), value = "mas_info",
          div(class = "insights-tab",
            uiOutput("mas_informacion_contenido")
          )
        )
      )
    )
  )
)
)
}
