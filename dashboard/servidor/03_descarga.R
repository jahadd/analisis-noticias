  # ---- Descarga del gráfico con su título y su n ----
  #
  # El título de cada gráfico vive en el h4 de su tarjeta, fuera del plot, así
  # que la imagen descargada salía sin título y sin contexto: un PNG suelto que
  # nadie podía interpretar después. Este botón reemplaza al de plotly, y al
  # pulsarlo escribe el título y el n DENTRO del gráfico, exporta, y lo deja
  # como estaba. La pantalla no cambia; el archivo sale autocontenido.
  descargable <- function(p, titulo, n_total = NULL, archivo = NULL) {
    if (is.null(archivo))
      archivo <- gsub("[^a-z0-9]+", "-", tolower(iconv(titulo, to = "ASCII//TRANSLIT")))
    pie <- if (is.null(n_total)) "" else {
      es <- identical(current_lang(), "es")
      total <- formatC(as.integer(n_total), format = "d",
                       big.mark = if (es) "." else ",",
                       decimal.mark = if (es) "," else ".")
      paste0(tr("chart.download.n_label"), " ", total)
    }
    js <- sprintf('function(gd) {
      if (gd._babelDownloading) return;
      gd._babelDownloading = true;
      var tPrev = gd.layout.title == null ? null : JSON.parse(JSON.stringify(gd.layout.title));
      var aPrev = (gd.layout.annotations || []).slice();
      var mPrev = Object.assign({}, gd.layout.margin || {});
      var pie = %s, titulo = %s;
      var extra = aPrev.slice();
      if (pie) extra.push({text: pie, xref: "paper", yref: "paper", x: 1, y: -0.16,
                           xanchor: "right", yanchor: "top", showarrow: false,
                           font: {size: 11, color: "#64748b"}});
      function restaurar() {
        return Plotly.relayout(gd, {title: tPrev, annotations: aPrev, margin: mPrev});
      }
      Plotly.relayout(gd, {
        "title.text": titulo, "title.font.size": 15, "title.x": 0, "title.xanchor": "left",
        "margin.t": (mPrev.t || 30) + 30, "margin.b": (mPrev.b || 30) + 26,
        annotations: extra
      }).then(function() {
        return Plotly.downloadImage(gd, {format: "png", scale: 2, filename: %s});
      }).then(restaurar, function(error) {
        return restaurar().then(function() { throw error; });
      }).catch(function(error) {
        console.error("No se pudo descargar el gráfico:", error);
      }).then(function() {
        gd._babelDownloading = false;
      });
    }',
      jsonlite::toJSON(pie, auto_unbox = TRUE),
      jsonlite::toJSON(titulo, auto_unbox = TRUE),
      jsonlite::toJSON(archivo, auto_unbox = TRUE))
    p %>% config(
      displayModeBar = TRUE, locale = current_lang(),
      modeBarButtonsToRemove = list("toImage"),
      modeBarButtonsToAdd = list(list(
        name = tr("chart.download.tooltip"),
        icon = htmlwidgets::JS("Plotly.Icons.camera"),
        click = htmlwidgets::JS(js)
      ))
    )
  }
