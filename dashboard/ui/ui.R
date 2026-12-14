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
    tags$script(HTML("
      function syncTabClass() {
        var active = $('.nav-tabs li.active a').attr('data-value') || '';
        if (active === 'mas_info') {
          $('body').addClass('tab-mas-info');
        } else {
          $('body').removeClass('tab-mas-info');
        }
      }
      // En celular, #sidebar-tab-filtros (selector de terminos/medio/sliders
      // de la pestaña activa) se reubica para quedar entre las pestañas y su
      // contenido, en vez de al final de todo junto con el resto del sidebar.
      // #sidebar-filtros-globales (rango de fechas + exclusion de palabras,
      // compartido por todas las pestañas) se reubica igual, justo encima de
      // #sidebar-tab-filtros -- si no, quedaba mas abajo que este ultimo,
      // enterrado al final del sidebar completo. Mueve los nodos reales (no
      // los clona) — el id sigue existiendo una sola vez en la pagina, asi
      // que no rompe el binding de Shiny. Selector con hijos directos
      // (.col-sm-9 > .tabbable > .tab-content) para alcanzar solo el
      // tabsetPanel principal, no el anidado 'tabs_medios'.
      function reubicarFiltrosMobile() {
        if (window.innerWidth > 767) return;
        var $filtrosGlobales = $('#sidebar-filtros-globales');
        var $filtros = $('#sidebar-tab-filtros');
        var $tabContent = $('#main-layout-wrapper > .row > .col-sm-9 > .tabbable > .tab-content');
        if ($filtros.length && $tabContent.length) {
          $filtros.insertBefore($tabContent);
        }
        if ($filtrosGlobales.length && $filtros.length) {
          $filtrosGlobales.insertBefore($filtros);
        }
      }
      $(document).on('shiny:connected', function() { setTimeout(syncTabClass, 200); setTimeout(reubicarFiltrosMobile, 200); });
      $(document).on('click', '.nav-tabs a', function() { setTimeout(syncTabClass, 50); });
      // Forzar resize de Plotly al mostrar cualquier tab (corrige gráficos cortados)
      $(document).on('shown.bs.tab', function() {
        setTimeout(function() { $(window).trigger('resize'); }, 50);
      });
      // Mantener la elección local mientras Shiny recalcula y reconstruye los
      // selectores. Las respuestas tardías no deben reponer marcas antiguas.
      var selectedWords = null;
      var savedWordLabels = Object.create(null);
      var syncQueued = false;
      function checkedWords(group) {
        return Array.prototype.map.call(group.querySelectorAll('input[type=checkbox]:checked'),
          function(box) { return box.value; });
      }
      function rememberWord(word, group) {
        if (savedWordLabels[word]) return;
        var box = group && Array.prototype.find.call(group.querySelectorAll('input[type=checkbox]'),
          function(input) { return input.value === word; });
        if (box) {
          savedWordLabels[word] = box.closest('label').cloneNode(true);
        } else {
          var label = document.createElement('label');
          label.className = 'checkbox-inline';
          var input = document.createElement('input');
          input.type = 'checkbox'; input.value = word;
          var text = document.createElement('span');
          text.textContent = word;
          label.appendChild(input); label.appendChild(text);
          savedWordLabels[word] = label;
        }
      }
      function applyWords() {
        if (selectedWords === null) return;
        ['terminos_evolucion', 'terminos_medios'].forEach(function(id) {
          var group = document.getElementById(id);
          if (!group) return;
          var options = group.querySelector('.shiny-options-group');
          Object.keys(savedWordLabels).forEach(function(word) {
            var exists = Array.prototype.some.call(group.querySelectorAll('input[type=checkbox]'),
              function(box) { return box.value === word; });
            if (exists || !options) return;
            var label = savedWordLabels[word].cloneNode(true);
            label.querySelector('input').name = id;
            options.appendChild(label);
          });
          var changed = false;
          Array.prototype.forEach.call(group.querySelectorAll('input[type=checkbox]'), function(box) {
            var shouldCheck = selectedWords.indexOf(box.value) !== -1;
            if (box.checked !== shouldCheck) { box.checked = shouldCheck; changed = true; }
          });
          if (changed && window.Shiny)
            Shiny.setInputValue(id, selectedWords, {priority: 'event'});
        });
      }
      function queueWords() {
        if (selectedWords === null || syncQueued) return;
        syncQueued = true;
        setTimeout(function() { syncQueued = false; applyWords(); }, 0);
      }
      function publishWords() {
        applyWords();
        if (!window.Shiny) return;
        Shiny.setInputValue('terminos_evolucion', selectedWords, {priority: 'event'});
        Shiny.setInputValue('terminos_medios', selectedWords, {priority: 'event'});
        Shiny.setInputValue('terminos_compartidos_usuario', {selected: selectedWords}, {priority: 'event'});
      }
      document.addEventListener('change', function(event) {
        var input = event.target;
        if (!event.isTrusted || !input || input.type !== 'checkbox') return;
        var group = input.closest('#terminos_evolucion, #terminos_medios');
        if (!group) return;
        selectedWords = checkedWords(group);
        selectedWords.forEach(function(word) { rememberWord(word, group); });
        publishWords();
      }, true);
      document.addEventListener('click', function(event) {
        if (!event.isTrusted) return;
        var item = event.target.closest('.frecuencia-termino-item[data-term]');
        if (!item) return;
        var word = item.getAttribute('data-term');
        if (selectedWords === null) {
          var active = document.querySelector('#tabs > .nav-tabs li.active a');
          var id = active && active.getAttribute('data-value') === 'medios' ?
            'terminos_medios' : 'terminos_evolucion';
          var group = document.getElementById(id);
          selectedWords = group ? checkedWords(group) : [];
        }
        if (selectedWords.indexOf(word) === -1) selectedWords.push(word);
        rememberWord(word, null);
        publishWords();
      }, true);
      $(document).on('change', '#terminos_evolucion, #terminos_medios', queueWords);
      $(document).on('shiny:connected', function() {
        var observer = new MutationObserver(queueWords);
        ['selector_terminos_evol', 'selector_terminos_medios'].forEach(function(id) {
          var output = document.getElementById(id);
          if (output) observer.observe(output, {childList: true, subtree: true});
        });
      });
      /* Cambio de idioma: ui(request) NO es reactivo en Shiny -- se evalua UNA
         SOLA VEZ por conexion/pagina, asi que el titulo, el sidebar completo,
         los titulos/descripciones de cada grafico y todo lo demas armado
         directamente ahi (no via renderUI/renderPlotly) no puede parchearse
         solo con JS sin duplicar el catalogo completo de dashboard/i18n.R en
         el cliente (que fue el enfoque anterior, BABEL_SHELL, y por eso solo
         cubria 4 claves sueltas del shell -- todo lo demas quedaba congelado
         en el idioma con el que cargo la pagina). En vez de eso: si el
         idioma pedido no coincide con window.__SERVER_LANG__ (el que ya uso
         el servidor para ESTE render, ver script anterior), se escribe la
         cookie babelos_lang y se recarga la pagina -- el proximo render usa
         el idioma correcto de punta a punta en un solo paso, sin necesidad
         de mantener un catalogo JS en paralelo. El contenido dinamico
         (renderUI/renderPlotly) sigue via current_lang()/tr() del lado del
         servidor, sincronizado sin recarga por Shiny.setInputValue mas
         abajo (cubre el intervalo breve antes de que la recarga ocurra). */
      function writeBabelCookie(lang) {
        try {
          document.cookie = 'babelos_lang=' + lang + '; path=/; max-age=31536000; samesite=lax';
        } catch (e) {}
      }

      function resolveBabelLanguage() {
        try {
          var stored = window.localStorage.getItem('babelos-language');
          if (stored === 'es' || stored === 'en') return stored;
        } catch (e) {}
        return window.__SERVER_LANG__ || 'es';
      }

      function applyBabelLanguage(lang) {
        if (lang !== 'es' && lang !== 'en') return;
        try { window.localStorage.setItem('babelos-language', lang); } catch (e) {}
        if (lang === window.__SERVER_LANG__) {
          try { window.sessionStorage.removeItem('babel-reload-guard'); } catch (e) {}
          if (window.Shiny) Shiny.setInputValue('babel_lang', lang);
          return;
        }
        try {
          // Ya recargamos una vez para este idioma exacto y el servidor sigue
          // sin coincidir (p. ej. cookies bloqueadas) -- no reintentar en bucle,
          // conformarse con la sincronizacion reactiva del lado cliente.
          if (window.sessionStorage.getItem('babel-reload-guard') === lang) {
            if (window.Shiny) Shiny.setInputValue('babel_lang', lang);
            return;
          }
          window.sessionStorage.setItem('babel-reload-guard', lang);
        } catch (e) {}
        writeBabelCookie(lang);
        window.location.reload();
      }

      $(document).on('shiny:connected', function() {
        applyBabelLanguage(resolveBabelLanguage());
      });
      $(document).on('click', '.news-language-switcher [data-babel-lang]', function() {
        applyBabelLanguage(this.getAttribute('data-babel-lang'));
      });
      window.addEventListener('message', function(event) {
        // Solo aceptar mensajes del mismo origen (el sitio padre sirve este
        // dashboard bajo /shiny/ en su mismo dominio).
        if (event.origin !== window.location.origin) return;
        if (event.data && event.data.type === 'babelos-language') {
          applyBabelLanguage(event.data.language);
        }
      });
      window.addEventListener('storage', function(event) {
        if (event.key === 'babelos-language') applyBabelLanguage(event.newValue);
      });
    ")),
    tags$style(HTML("
      /* === BASE === */
      body {
        background-color: #f0f4f8;
        font-family: 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', 'Helvetica Neue', Arial, sans-serif;
        font-size: 14px;
      }
      /* === HEADER === */
      .dashboard-title {
        font-family: 'Inter', -apple-system, BlinkMacSystemFont, 'Segoe UI', 'Helvetica Neue', Arial, sans-serif;
        font-size: 3.3rem;
        font-weight: 800;
        color: #0f172a;
        letter-spacing: -0.04em;
        line-height: 1.15;
        margin: 0 0 0.3rem 0;
        padding-bottom: 0;
        border-bottom: none;
      }
      .titulo-row {
        display: flex;
        align-items: flex-end;
        justify-content: space-between;
        gap: 16px;
        padding-bottom: 0.9rem;
        border-bottom: 3px solid #0d6efd;
        margin-bottom: 0.75rem;
      }
      .titulo-row .dashboard-title { border-bottom: none !important; padding-bottom: 0 !important; margin-bottom: 0 !important; }
      .dashboard-subtitle {
        font-size: 1.5rem;
        color: #64748b;
        margin: 0 0 1rem 0;
        font-weight: 400;
        letter-spacing: 0.01em;
      }
      /* El botón de volver al escritorio lo pone únicamente la página wrapper
         /analisis-noticias-chile (fijo, superpuesto sobre el iframe). Este
         título igual reserva el padding-right SIEMPRE (también en modo
         iframe) para no quedar debajo de ese botón externo. */
      .titulo-row { position: relative; padding-right: 150px; }
      /* Selector de idioma: solo tiene sentido en la pestaña standalone (el
         idioma embebido lo define la configuración de la página padre y ya
         llega sincronizado vía cookie/postMessage). */
      .news-language-switcher { display: none; }
      .standalone .news-language-switcher { display: flex; gap: 4px; }
      .news-language-switcher .lang-btn {
        border: 1px solid #e2e8f0; background: #fff; color: #64748b;
        border-radius: 7px; padding: 5px 10px; font-size: 1.2rem; font-weight: 700;
        letter-spacing: 0.03em; cursor: pointer; transition: all 0.14s;
      }
      .news-language-switcher .lang-btn:hover { border-color: #cbd5e1; color: #0f172a; }
      .news-language-switcher .lang-btn.active { background: #0d6efd; border-color: #0d6efd; color: #fff; }
      /* === LAYOUT === */
      .container-fluid { padding-left: 2rem !important; padding-right: 2rem !important; }
      /* Main content column: breathing room from sidebar */
      .col-sm-9 { padding-left: 2rem !important; padding-right: 2.5rem !important; }
      /* Sidebar left margin */
      .col-sm-3 { padding-left: 0 !important; padding-right: 0 !important; }
      /* === SIDEBAR === */
      .well {
        background: #ffffff !important;
        border: none !important;
        border-right: 1px solid #e8edf3 !important;
        border-radius: 0 !important;
        box-shadow: 3px 0 20px rgba(15,23,42,0.06) !important;
        padding: 1.5rem 1.1rem 2rem 1.2rem !important;
        min-height: 100vh;
        margin-bottom: 0 !important;
      }
      .sidebar-seccion { margin-bottom: 1.1rem; }
      .sidebar-seccion .control-label {
        font-weight: 600; font-size: 1.32rem; letter-spacing: 0.07em;
        text-transform: uppercase; margin-bottom: 8px;
        display: block; color: #64748b;
      }
      .sidebar-terminos { margin-top: 1rem; padding-top: 1rem; border-top: 1px solid #e2e8f0; }
      .sidebar-medio-destacados { border-top: 1px solid #e2e8f0; padding-top: 1rem; margin-top: 0.25rem; }
      /* === PRESET BUTTONS === */
      .preset-buttons { display: grid; grid-template-columns: 1fr 1fr 1fr; gap: 5px; margin: 8px 0 0 0; }
      .preset-buttons .btn {
        font-size: 1.32rem; font-weight: 500; padding: 8px 4px;
        background: #f8fafc; border: 1px solid #e2e8f0; color: #475569;
        border-radius: 6px; text-align: center; white-space: nowrap; overflow: hidden; text-overflow: ellipsis;
        transition: all 0.14s;
      }
      .preset-buttons .btn:hover { background: #e2e8f0; border-color: #cbd5e1; color: #0f172a; }
      /* === TAB NAVIGATION === */
      .nav-tabs {
        border-bottom: 2px solid #e2e8f0 !important;
        margin-bottom: 0 !important;
        gap: 0;
      }
      .nav-tabs > li > a {
        border: none !important;
        border-bottom: 2px solid transparent !important;
        border-radius: 0 !important;
        padding: 0.85rem 1.4rem !important;
        color: #64748b !important;
        font-weight: 500 !important;
        font-size: 1.5rem !important;
        letter-spacing: 0.01em;
        margin-bottom: -2px !important;
        background: transparent !important;
        transition: color 0.15s, border-color 0.15s;
      }
      .nav-tabs > li.active > a,
      .nav-tabs > li.active > a:hover,
      .nav-tabs > li.active > a:focus {
        color: #0d6efd !important;
        border-bottom: 2px solid #0d6efd !important;
        background: transparent !important;
        font-weight: 600 !important;
      }
      .nav-tabs > li > a:hover {
        color: #0f172a !important;
        border-bottom: 2px solid #cbd5e1 !important;
        background: transparent !important;
      }
      .tab-content { padding-top: 1.5rem; }
      /* === SECTION HEADINGS === */
      .tab-content h4 {
        font-size: 1.73rem;
        font-weight: 700;
        color: #0f172a;
        letter-spacing: -0.01em;
        margin: 0 0 0.25rem 0;
        padding: 0;
      }
      /* === SECTION CARDS (chart wrappers) === */
      .chart-card {
        background: #ffffff;
        border: 1px solid #e8edf3;
        border-radius: 14px;
        padding: 1.4rem 1.4rem 1.1rem 1.4rem;
        margin-bottom: 1.4rem;
        box-shadow: 0 2px 14px rgba(15,23,42,0.07), 0 1px 3px rgba(15,23,42,0.04);
        overflow: visible;
      }
      .chart-card h4 { margin-bottom: 0.2rem; }
      /* === METRIC CARDS === */
      .small-metric { font-size: 1.47rem; color: #64748b; margin: 4px 0 0.75rem 0; }
      .card-box {
        padding: 20px 22px;
        border-radius: 14px;
        background: #ffffff;
        border: 1px solid #e8edf3;
        box-shadow: 0 2px 14px rgba(15,23,42,0.07), 0 1px 3px rgba(15,23,42,0.04);
      }
      .card-box .valor {
        font-size: 3.15rem;
        font-weight: 800;
        color: #0d6efd;
        letter-spacing: -0.04em;
        line-height: 1;
        display: block;
        margin-bottom: 4px;
      }
      .card-box .etiqueta {
        font-size: 1.32rem;
        font-weight: 600;
        text-transform: uppercase;
        letter-spacing: 0.08em;
        color: #94a3b8;
      }
      /* === SENTIMENT === */
      .sent-kpi { position: relative; overflow: hidden; }
      .sent-kpi::before { content:''; position:absolute; top:0; left:0; right:0; height:4px; background: var(--c, #0d6efd); }
      .sent-kpi .valor { color: var(--c, #0d6efd); }
      .sent-kpi.neg { --c:#dc2626; } .sent-kpi.neu { --c:#94a3b8; } .sent-kpi.pos { --c:#16a34a; } .sent-kpi.net { --c:#0d6efd; }
      .sent-kpi .delta { font-size:1.3rem; font-weight:700; margin-left:7px; letter-spacing:0; }
      .sent-kpi .delta.up { color:#16a34a; } .sent-kpi .delta.down { color:#dc2626; } .sent-kpi .delta.flat { color:#94a3b8; }
      .sent-bar { display:flex; height:38px; border-radius:10px; overflow:hidden; border:1px solid #e8edf3; box-shadow: inset 0 1px 2px rgba(15,23,42,0.05); }
      .sent-bar .seg { display:flex; align-items:center; justify-content:center; color:#fff; font-weight:700; font-size:1.4rem; min-width:0; text-shadow:0 1px 2px rgba(0,0,0,0.12); transition:flex-basis .25s ease; }
      .sent-bar .seg.neg { background:#dc2626; } .sent-bar .seg.neu { background:#94a3b8; } .sent-bar .seg.pos { background:#16a34a; }
      .sent-legend { display:flex; gap:18px; margin-top:10px; font-size:1.3rem; color:#64748b; }
      .sent-legend span { display:inline-flex; align-items:center; gap:6px; }
      .sent-legend i { width:11px; height:11px; border-radius:3px; display:inline-block; }
      .sent-chip { display:inline-block; padding:3px 12px; border-radius:20px; font-size:1.28rem; font-weight:600; white-space:nowrap; }
      .sent-chip.neg { background:#fef2f2; color:#b91c1c; border:1px solid #fecaca; }
      .sent-chip.neu { background:#f1f5f9; color:#475569; border:1px solid #e2e8f0; }
      .sent-chip.pos { background:#f0fdf4; color:#15803d; border:1px solid #bbf7d0; }
      .sent-tabla { width:100%; border-collapse:collapse; }
      .sent-tabla td { padding:11px 8px; border-bottom:1px solid #f1f5f9; font-size:1.46rem; color:#1e293b; vertical-align:middle; line-height:1.35; }
      .sent-tabla tr:hover td { background:#f8fafc; }
      .sent-tabla .meta-celda { white-space:nowrap; }
      .sent-tabla .fecha { color:#94a3b8; font-size:1.25rem; display:block; }
      .sent-tabla .medio { color:#64748b; font-size:1.25rem; font-weight:600; display:block; }
      .sent-tabla .conf { color:#94a3b8; font-size:1.22rem; white-space:nowrap; text-align:right; }
      .sent-meta { font-size:1.34rem; color:#94a3b8; margin:2px 4px 1.4rem 4px; }
      .sent-meta b { color:#475569; font-weight:700; }
      .sent-aviso-rango {
        display:flex; align-items:baseline; gap:9px;
        background:#fffbeb; border:1px solid #fde68a; border-radius:10px;
        padding:10px 16px; margin-bottom:1.4rem;
        font-size:1.36rem; color:#92400e; line-height:1.45;
      }
      .sent-aviso-rango b { font-weight:700; }
      /* sentimiento: barra interactiva + control de medio */
      .sent-bar .seg { cursor:pointer; transition:flex-basis .25s ease, opacity .15s ease, filter .15s ease; }
      .sent-bar .seg:hover { filter:brightness(1.09); }
      .sent-bar.has-sel .seg { opacity:0.38; }
      .sent-bar.has-sel .seg.active { opacity:1; box-shadow: inset 0 0 0 3px rgba(255,255,255,0.9); }
      .sent-filtro-activo { margin-top:11px; font-size:1.34rem; color:#475569; display:flex; align-items:center; gap:9px; flex-wrap:wrap; }
      .sent-filtro-activo .limpiar { color:#0d6efd; cursor:pointer; font-weight:600; text-decoration:none; border:none; background:none; padding:0; font-size:1.34rem; }
      .sent-filtro-activo .limpiar:hover { text-decoration:underline; }
      .sent-control { display:flex; align-items:flex-end; gap:14px; flex-wrap:wrap; margin-bottom:1.4rem; padding:1.1rem 1.4rem; }
      .sent-control .titulo { flex:1; min-width:200px; }
      .sent-control .titulo h4 { margin:0 0 2px 0; }
      .sent-control .selector { min-width:230px; }
      .sent-control .selector .control-label { font-weight:600; font-size:1.2rem; letter-spacing:0.07em; text-transform:uppercase; color:#64748b; margin-bottom:5px; display:block; }
      .sent-hint { font-size:1.28rem; color:#94a3b8; margin:3px 0 0 0; }
      /* sentimiento: fila superior — tono neto (card aparte) + distribución con selector */
      .sent-toprow { display:flex; flex-wrap:wrap; gap:1.4rem; margin-bottom:1.4rem; align-items:stretch; }
      .sent-net-card { flex:1 1 280px; display:flex; flex-direction:column; justify-content:center; border-radius:14px; border:1px solid #e8edf3; padding:1.7rem 1.9rem; box-shadow:0 2px 14px rgba(15,23,42,0.07),0 1px 3px rgba(15,23,42,0.04); }
      .sent-net-card .lbl { font-size:1.22rem; font-weight:700; text-transform:uppercase; letter-spacing:0.11em; opacity:0.72; }
      .sent-net-card .big { font-size:4.6rem; font-weight:800; line-height:1; letter-spacing:-0.045em; margin:8px 0 7px; }
      .sent-net-card .desc { font-size:1.5rem; font-weight:600; opacity:0.9; }
      .sent-net-card .vs { font-size:1.16rem; font-weight:600; text-transform:uppercase; letter-spacing:0.07em; margin-top:11px; opacity:0.6; }
      .sent-net-card.neg { background:linear-gradient(135deg,#fff5f5,#fcdcdc); color:#b91c1c; border-color:#f7c9c9; }
      .sent-net-card.pos { background:linear-gradient(135deg,#f2fdf5,#d3f4dd); color:#15803d; border-color:#bfe9cb; }
      .sent-net-card.neu { background:linear-gradient(135deg,#fbfcfe,#eaeff5); color:#475569; }
      .sent-distrib-card { flex:2 1 430px; margin-bottom:0; }
      .sent-card-head { display:flex; justify-content:space-between; align-items:center; gap:16px; flex-wrap:wrap; margin-bottom:16px; }
      .sent-card-head h4 { margin:0; }
      .sent-medio { display:flex; align-items:center; gap:11px; }
      .sent-medio .lbl { font-size:1.16rem; font-weight:700; text-transform:uppercase; letter-spacing:0.08em; color:#94a3b8; white-space:nowrap; }
      .sent-medio .form-group { margin:0; }
      .sent-medio .selectize-control { margin:0; min-width:200px; }
      .sent-medio .selectize-input { border-radius:9px; border:1.5px solid #e2e8f0; padding:9px 14px; font-size:1.4rem; font-weight:600; color:#0f172a; box-shadow:none; }
      .sent-medio .selectize-input.focus { border-color:#0d6efd; box-shadow:0 0 0 3px rgba(13,110,253,0.12); }
      .sent-legend.vals span { font-weight:600; color:#475569; font-size:1.32rem; }
      .sent-paginacion .btn-sm { font-size:1.28rem; border-radius:8px; }
      /* === HR SEPARATORS === */
      hr { border: none; border-top: 1px solid #e2e8f0; margin: 1.25rem 0; }
      /* === FORMS & INPUTS === */
      .form-control {
        border-radius: 7px !important;
        border-color: #e2e8f0 !important;
        font-size: 1.5rem !important;
        color: #0f172a !important;
        box-shadow: none !important;
      }
      .form-control:focus {
        border-color: #0d6efd !important;
        box-shadow: 0 0 0 3px rgba(13,110,253,0.1) !important;
      }
      .busqueda-termino { margin-top: 1rem; padding-top: 1rem; border-top: 1px solid #e2e8f0; }
      .busqueda-termino .control-label {
        font-weight: 600; font-size: 1.32rem; letter-spacing: 0.07em;
        text-transform: uppercase; margin-bottom: 8px; display: block; color: #64748b;
      }
      .busqueda-termino .form-group { margin-bottom: 0.5rem; }
      .busqueda-termino .form-control {
        width: 100%; max-width: 100%; padding: 9px 13px;
        border-radius: 7px; border: 1px solid #e2e8f0; font-size: 1.5rem;
      }
      .busqueda-termino .form-control:focus {
        border-color: #0d6efd; box-shadow: 0 0 0 3px rgba(13,110,253,0.1); outline: none;
      }
      .busqueda-termino .form-control::placeholder { color: #94a3b8; }
      /* === TERM CHIPS === */
      .term-chips-box { padding: 6px 0; }
      .term-chips-box .shiny-options-group { display: flex; flex-wrap: wrap; gap: 6px; }
      .term-chips-box .checkbox { margin: 0; }
      .term-chips-box .checkbox-inline {
        margin: 0; padding: 7px 16px; border-radius: 20px;
        border: 1.5px solid #e2e8f0; background: #f8fafc; cursor: pointer;
        font-size: 1.43rem; font-weight: 500; color: #475569;
        transition: all 0.14s;
      }
      .term-chips-box .checkbox-inline:hover { background: #f1f5f9; border-color: #cbd5e1; }
      .term-chips-box label.checkbox-inline:has(input:checked) {
        background: #0d6efd; border-color: #0d6efd; color: #fff;
      }
      .term-chips-box label { cursor: pointer; }
      .term-chips-box input[type='checkbox'] { display: none; }
      /* === FREQUENCY ITEMS === */
      .frecuencia-termino-valor {
        margin-top: 8px; padding: 10px 14px;
        border-radius: 8px; background: #eff6ff; border: 1px solid #bfdbfe;
        font-size: 1.5rem; color: #1d4ed8;
      }
      .frecuencia-termino-valor .numero { font-size: 1.88rem; font-weight: 700; }
      .frecuencia-termino-msg { font-size: 1.43rem; color: #94a3b8; margin: 8px 0 0 0; }
      .frecuencia-termino-lista { margin-top: 8px; max-height: 320px; overflow-y: auto; }
      .frecuencia-termino-item {
        padding: 8px 12px; margin-bottom: 4px; border-radius: 7px;
        background: #eff6ff; border: 1px solid #bfdbfe;
        font-size: 1.46rem; color: #1d4ed8;
        display: flex; justify-content: space-between; align-items: baseline; gap: 8px;
        cursor: pointer; transition: all 0.13s;
      }
      .frecuencia-termino-item:hover {
        background: #dbeafe; border-color: #0d6efd;
        box-shadow: 0 0 0 1px rgba(13,110,253,0.2);
      }
      .frecuencia-termino-nombre { font-weight: 500; word-break: break-word; }
      .frecuencia-termino-num { font-weight: 700; white-space: nowrap; }
      /* === NEWS SEARCH === */
      .busqueda-noticias { margin-bottom: 0.6rem; }
      .busqueda-noticias .form-group { margin-bottom: 0; }
      .busqueda-noticias .form-control {
        padding: 9px 15px; border-radius: 7px; border: 1px solid #e2e8f0; font-size: 1.19rem;
      }
      .busqueda-noticias .form-control:focus { border-color: #0d6efd; box-shadow: 0 0 0 3px rgba(13,110,253,0.1); }
      .busqueda-noticias .selectize-control { margin-bottom: 0; }
      .busqueda-noticias .selectize-control .selectize-input {
        border: 1px solid #e2e8f0 !important; border-radius: 7px !important;
        padding: 9px 15px !important; font-size: 1.19rem !important;
        box-shadow: none !important; min-height: unset !important; line-height: 1.5 !important;
      }
      .busqueda-noticias .selectize-control .selectize-input.focus {
        border-color: #0d6efd !important; box-shadow: 0 0 0 3px rgba(13,110,253,0.1) !important;
      }
      /* === NEWS SECTION === */
      .seccion-ultimas-noticias { background: #fff; border: 1px solid #e8edf3; border-radius: 14px; padding: 1.4rem 1.4rem 1rem; box-shadow: 0 2px 14px rgba(15,23,42,0.07), 0 1px 3px rgba(15,23,42,0.04); }
      .seccion-ultimas-noticias h4 { margin-bottom: 0.75rem; }
      /* === TABLE === */
      .shiny-output-container .table { font-size: 1.5rem; border-collapse: separate; border-spacing: 0; }
      .shiny-output-container .table thead th {
        font-weight: 600; font-size: 1.32rem; text-transform: uppercase;
        letter-spacing: 0.07em; color: #64748b; border-bottom: 2px solid #e2e8f0;
        padding: 10px 12px; background: #f8fafc;
      }
      .shiny-output-container .table tbody tr td { padding: 9px 12px; border-bottom: 1px solid #f1f5f9; vertical-align: middle; }
      .shiny-output-container .table tbody tr:last-child td { border-bottom: none; }
      .shiny-output-container .table-striped tbody tr:nth-of-type(odd) td { background-color: #f8fafc; }
      .shiny-output-container .table-hover tbody tr:hover td { background-color: #eff6ff; }
      /* === PAGINATION === */
      .shiny-output-container .btn-sm { font-size: 1.43rem; border-radius: 6px; }
      /* === MÁS INFORMACIÓN (non-Win95) === */
      .insights-tab { width: 100%; max-width: 100%; padding: 0; font-size: 1.4rem; line-height: 1.6; color: #2d3748; }
      .insights-tab h4 { font-size: 1.75rem; font-weight: 600; color: #1a1a2e; margin-bottom: 1rem; letter-spacing: -0.02em; }
      .insights-subtitle { font-size: 1.4rem; color: #4a5568; margin-bottom: 2rem; line-height: 1.6; }
      .insight-contenido { padding: 0; margin: 0; font-size: 1.4rem; line-height: 1.65; color: #2d3748; }
      .insight-contenido .insight-titulo { font-size: 1.75rem; font-weight: 600; color: #1a1a2e; margin: 0 0 1.25rem 0; letter-spacing: -0.02em; padding-bottom: 0.75rem; border-bottom: 2px solid #e2e8f0; }
      .insight-contenido .insight-texto { margin: 0 0 1rem 0; font-size: 1.4rem; color: #2d3748; line-height: 1.65; }
      .insight-contenido .insight-texto:last-child { margin-bottom: 0; }
      .insight-contenido a.insight-link { color: #0d6efd; text-decoration: none; border-bottom: 1px solid #0d6efd; }
      .insight-contenido a.insight-link:hover { text-decoration: underline; }
      .insight-contenido .insight-imagen { max-width: 100%; height: auto; display: block; margin: 1rem 0; border-radius: 8px; }
      .insight-contenido .insight-imagenes-fila { display: flex; flex-wrap: wrap; gap: 1rem; margin: 1rem 0; align-items: flex-start; }
      .insight-contenido .insight-imagenes-fila .insight-imagen { flex: 1 1 280px; max-width: 100%; margin: 0; }
      .sidebar-insights { margin-bottom: 0; }
      .sidebar-insights .shiny-options-group { display: flex; flex-direction: column; gap: 0; }
      .sidebar-insights .radio { margin: 0; }
      .sidebar-insights input[type='radio'] { display: none; }
      .sidebar-insights .radio label { padding: 0.75rem 0; margin: 0; border: none; border-bottom: 1px solid #e2e8f0; background: transparent; cursor: pointer; display: block; font-size: 1.25rem; font-weight: 400; color: #475569; transition: color 0.2s ease, font-weight 0.2s ease; }
      .sidebar-insights .radio label:last-of-type { border-bottom: none; }
      .sidebar-insights .radio label:hover { color: #1e293b; }
      .sidebar-insights .radio input:checked + label, .sidebar-insights .radio label:has(input:checked) { color: #0d6efd; font-weight: 600; background: transparent; }
      .mi-header { background: linear-gradient(135deg, #1a1a2e 0%, #0d3b7a 100%); border-radius: 12px; padding: 2.5rem 2rem; margin-bottom: 2rem; color: #fff; }
      .mi-header h1 { font-size: 1.5rem; font-weight: 700; margin: 0 0 0.5rem 0; color: #fff; letter-spacing: -0.02em; }
      .mi-header p { font-size: 1.05rem; color: rgba(255,255,255,0.8); margin: 0 0 1.25rem 0; }
      .mi-badges { display: flex; flex-wrap: wrap; gap: 8px; }
      .mi-badge { background: rgba(255,255,255,0.15); border: 1px solid rgba(255,255,255,0.3); border-radius: 20px; padding: 4px 14px; font-size: 0.85rem; color: #fff; }
      .mi-card { background: #fff; border: 1px solid #e2e8f0; border-radius: 10px; padding: 1.5rem; margin-bottom: 1.5rem; box-shadow: 0 1px 4px rgba(0,0,0,0.06); }
      .mi-card h3 { font-size: 1.1rem; font-weight: 700; color: #1a1a2e; margin: 0 0 1rem 0; padding-bottom: 0.6rem; border-bottom: 2px solid #e2e8f0; }
      .mi-feature { display: flex; align-items: flex-start; gap: 12px; margin-bottom: 0.85rem; }
      .mi-feature:last-child { margin-bottom: 0; }
      .mi-feature-icon { font-size: 1.4rem; flex-shrink: 0; width: 32px; text-align: center; }
      .mi-feature-text strong { display: block; font-size: 0.95rem; color: #1a1a2e; margin-bottom: 2px; }
      .mi-feature-text span { font-size: 0.88rem; color: #64748b; }
      .mi-chips { display: flex; flex-wrap: wrap; gap: 6px; }
      .mi-chip { font-size: 0.8rem; padding: 3px 10px; border-radius: 20px; border: 1px solid #dee2e6; background: #f8f9fa; color: #374151; }
      .mi-chip-tv { background: #e7f1ff; border-color: #b6d4fe; color: #0d4ea6; }
      .mi-chip-radio { background: #e8f5e9; border-color: #a5d6a7; color: #1b5e20; }
      .mi-chip-print { background: #fff3e0; border-color: #ffcc80; color: #e65100; }
      .mi-chip-digital { background: #f3e8ff; border-color: #d8b4fe; color: #6b21a8; }
      .mi-group-label { font-size: 0.75rem; font-weight: 600; text-transform: uppercase; letter-spacing: 0.06em; color: #94a3b8; margin: 0.75rem 0 0.4rem 0; display: block; }
      .mi-step { display: flex; align-items: flex-start; gap: 14px; margin-bottom: 0.9rem; }
      .mi-step:last-child { margin-bottom: 0; }
      .mi-step-num { background: #0d6efd; color: #fff; border-radius: 50%; width: 26px; height: 26px; font-size: 0.8rem; font-weight: 700; display: flex; align-items: center; justify-content: center; flex-shrink: 0; margin-top: 1px; }
      .mi-step-text { font-size: 0.92rem; color: #374151; line-height: 1.5; }
      .mi-footer { display: flex; flex-wrap: wrap; gap: 12px; padding-top: 1rem; border-top: 1px solid #e2e8f0; margin-top: 0.5rem; }
      .mi-footer a { font-size: 0.85rem; color: #0d6efd; text-decoration: none; display: flex; align-items: center; gap: 5px; }
      .mi-footer a:hover { text-decoration: underline; }
      /* Ocultar sidebar en tab Más información */
      body.tab-mas-info .col-sm-3 { display: none !important; }
      body.tab-mas-info .col-sm-9 { width: 100% !important; max-width: 100% !important; padding: 0 1rem !important; }
      body.tab-mas-info .tab-content { width: 100%; }
      /* Win95 aesthetic para Más información */
      .mi-w95 {
        font-family: 'VT323', monospace;
        font-size: 20px;
        color: #000;
        padding: 1.25rem;
        line-height: 1.4;
        width: 100%;
        box-sizing: border-box;
        image-rendering: pixelated;
      }
      .mi-w95-win {
        border: 2px solid #fff;
        border-right-color: #808080;
        border-bottom-color: #808080;
        background: #c0c0c0;
        margin-bottom: 1rem;
      }
      .mi-w95-titlebar {
        background: #000080;
        color: #fff;
        font-family: 'Press Start 2P', monospace;
        font-size: 8px;
        padding: 4px 8px;
        display: flex;
        align-items: center;
        gap: 6px;
        user-select: none;
        line-height: 1.6;
      }
      .mi-w95-titlebar-credit { background: linear-gradient(90deg, #000080 0%, #1084d0 60%, #000080 100%); }
      .mi-w95-body {
        padding: 10px 14px;
        border: 2px solid #808080;
        border-right-color: #fff;
        border-bottom-color: #fff;
        margin: 4px;
      }
      .mi-w95 p { margin: 0 0 5px 0; font-family: 'VT323', monospace; font-size: 20px; color: #000; }
      .mi-w95 a { color: #000080; text-decoration: underline; font-family: 'VT323', monospace; font-size: 20px; }
      .mi-w95 strong { font-weight: bold; }
      .mi-w95-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 1rem; }
      .mi-w95-badges { display: flex; flex-wrap: wrap; gap: 6px; margin-top: 8px; }
      .mi-w95-badge {
        background: #000080; color: #fff;
        font-family: 'Press Start 2P', monospace; font-size: 6px;
        padding: 3px 8px;
        border: 2px solid #fff; border-right-color: #808080; border-bottom-color: #808080;
      }
      .mi-w95-blink { animation: blink95 1s step-start infinite; }
      @keyframes blink95 { 0%,100%{opacity:1} 50%{opacity:0} }
      .mi-w95-chips { display: flex; flex-wrap: wrap; gap: 4px; margin-top: 4px; }
      .mi-w95-chip {
        font-family: 'VT323', monospace; font-size: 17px; padding: 1px 8px;
        border: 2px solid #fff; border-right-color: #808080; border-bottom-color: #808080;
        background: #c0c0c0; color: #000;
      }
      .mi-w95-chip-tv    { background: #cce0ff; }
      .mi-w95-chip-radio { background: #ccf0cc; }
      .mi-w95-chip-print { background: #fff0cc; }
      .mi-w95-chip-dig   { background: #f0ccff; }
      .mi-w95-group-label {
        font-family: 'Press Start 2P', monospace; font-size: 7px;
        color: #000080; margin: 10px 0 4px 0; display: block;
      }
      .mi-w95-feature { display: flex; gap: 8px; margin-bottom: 6px; align-items: flex-start; }
      .mi-w95-feature-bullet { color: #000080; font-family: 'Press Start 2P', monospace; font-size: 8px; flex-shrink: 0; padding-top: 4px; }
      .mi-w95-step { display: flex; gap: 8px; margin-bottom: 8px; align-items: flex-start; }
      .mi-w95-step-num {
        background: #000080; color: #fff;
        font-family: 'Press Start 2P', monospace; font-size: 7px;
        min-width: 20px; height: 20px;
        display: flex; align-items: center; justify-content: center; flex-shrink: 0;
        border: 2px solid #fff; border-right-color: #808080; border-bottom-color: #808080;
      }
      .mi-w95-statusbar {
        background: #c0c0c0;
        border-top: 2px solid #808080; border-bottom: 2px solid #fff;
        padding: 3px 10px;
        display: flex; gap: 1rem; flex-wrap: wrap; align-items: center;
        font-family: 'VT323', monospace; font-size: 16px; color: #000;
      }
      .mi-w95-statusbar a { color: #000080; text-decoration: underline; font-size: 16px; }
      .mi-w95-statusbar span { color: #444; margin-left: auto; }
      /* ══════════════════════════════════════════════════════════════════
         MOBILE — el sidebarLayout de Bootstrap 3 ya apila sidebar→contenido
         de forma nativa a los 767px (col-sm-* sin col-xs-*). Todo lo de
         abajo depende de que ese apilado ya haya ocurrido, por eso usa el
         mismo punto de corte exacto en vez de uno propio (si no, queda una
         franja donde el sidebar ya se apiló pero nada de esto entró todavía).
         ══════════════════════════════════════════════════════════════════ */
      @media (max-width: 767px) {
        .mi-w95-grid { grid-template-columns: 1fr; }

        /* Sin esto el sidebar apilado ocupa el viewport entero — estaba
           pensado para cuando vivía al costado, a toda la altura de la
           pantalla — y el contenido principal queda empujado fuera de vista. */
        .well { min-height: auto; }

        .container-fluid { padding-left: 0.9rem !important; padding-right: 0.9rem !important; }
        .col-sm-9 { padding-left: 0.9rem !important; padding-right: 0.9rem !important; }

        /* Pestañas + contenido antes que los filtros por pestaña: sin esto,
           sidebarPanel (que Shiny siempre renderiza antes que mainPanel en
           el DOM) deja las pestañas enterradas debajo de toda la columna de
           filtros. Selector con hijo directo (#main-layout-wrapper > .row)
           a propósito, para no afectar ningun otro fluidRow()/column() del
           resto del archivo (ej. las tarjetas metricas de Tendencias). */
        #main-layout-wrapper > .row { display: flex; flex-direction: column; }
        #main-layout-wrapper > .row > .col-sm-9 { order: 1; }
        #main-layout-wrapper > .row > .col-sm-3 { order: 2; }

        /* #sidebar-tab-filtros (selector de términos / medio / sliders de
           la pestaña activa) y #sidebar-filtros-globales (fechas + exclusion
           de palabras) los reubica el JS de mas abajo para que queden entre
           las pestañas y el contenido, en vez de al final de todo junto con
           el resto del sidebar. Estilo propio porque dejan de estar dentro
           de la columna gris del sidebar. */
        #sidebar-tab-filtros, #sidebar-filtros-globales {
          background: #fff; border: 1px solid #e8edf3; border-radius: 10px;
          padding: 1rem 1.1rem; margin: 0.9rem 0;
          box-shadow: 0 2px 14px rgba(15,23,42,0.05);
        }

        /* Los 3 controles de sidebar que en escritorio se empujaban con
           margin-top gigante (20/27/65rem) para alinearse con contenido de
           la columna de al lado — en mobile esa columna ya no está al costado.
           Selectores que ya distinguen exactamente esos 3 casos sin tocar
           el markup: el único .sidebar-seccion anidado dentro de
           .sidebar-terminos (tab Medios→Conceptos por medio) y el último
           hijo de .sidebar-medio-destacados (Términos destacados / Volumen
           de datos). */
        .sidebar-terminos .sidebar-seccion,
        .sidebar-medio-destacados > div:last-child {
          margin-top: 1rem !important;
        }

        /* Pestañas (tabs principales + tabs_medios anidado, 8 etiquetas de
           texto largo en total) no entran en ~360-400px. .nav-tabs de
           Bootstrap 3 usa float, no flex — se convierte para poder armar una
           tira horizontal scrolleable en vez de romper el layout con wrap. */
        .nav-tabs {
          display: flex !important;
          flex-wrap: nowrap !important;
          overflow-x: auto;
          -webkit-overflow-scrolling: touch;
        }
        .nav-tabs > li { float: none; flex: 0 0 auto; }
        .nav-tabs > li > a {
          font-size: 1.05rem !important;
          padding: 0.65rem 0.9rem !important;
          white-space: nowrap;
        }

        /* #tabs_medios (las 4 sub-pestañas de Medios) no entra en una sola
           fila ni en telefonos de ancho estandar (~390px): Red de palabras
           quedaba casi entera fuera del area visible del scroll horizontal
           de arriba, sin ninguna pista (flecha, degradé) de que hubiera más
           pestañas -- la opción no era descubrible. A diferencia de la barra
           superior (#tabs, que sí entra completa en una fila), esta anidada
           se deja envolver en 2 filas en vez de heredar el scroll silencioso. */
        #tabs_medios {
          flex-wrap: wrap !important;
          overflow-x: visible;
        }

        .preset-buttons { grid-template-columns: 1fr 1fr; }
        .preset-buttons .btn { font-size: 1.1rem; }

        /* Fila de búsqueda+filtro de noticias (flex fijo 2:1, sin clase en
           el contenedor): :has() llega al padre sin tocar el markup R.
           Tambien alcanza (inofensivo) al selector de medio de Sentimiento,
           que ya tenia flex-wrap propio. */
        div:has(> .busqueda-noticias) { flex-wrap: wrap !important; }
        .busqueda-noticias { flex: 1 1 100% !important; min-width: 0 !important; }

        /* Alto de los graficos Plotly: vienen fijos en px como argumento
           del lado R (no es una clase CSS reutilizable), pensados para
           pantallas grandes. El ancho ya es responsive al contenedor — el
           propio archivo ya fuerza un resize de Plotly al cambiar de tab
           (ver 'shown.bs.tab' mas abajo), asi que el override de alto por
           CSS es suficiente sin tocar la firma de plotlyOutput(). */
        #grafico_por_medio, #grafico_por_medio .js-plotly-plot,
        #red_coocurrencia_plotly, #red_coocurrencia_plotly .js-plotly-plot,
        #grafico_conceptos_por_medio, #grafico_conceptos_por_medio .js-plotly-plot,
        #grafico_sentimiento_por_fuente, #grafico_sentimiento_por_fuente .js-plotly-plot {
          height: 420px !important;
        }
        #grafico_top_terminos, #grafico_top_terminos .js-plotly-plot,
        #grafico_terminos_por_medio, #grafico_terminos_por_medio .js-plotly-plot {
          height: 400px !important;
        }

        /* Modales de size='l' (~900px) sin tratamiento de mobile por defecto
           en Bootstrap 3. */
        .modal-dialog { max-width: calc(100vw - 24px) !important; margin: 12px auto !important; }

        /* Encabezado: en escritorio el h1 y el selector de idioma (modo
           standalone) conviven en una sola fila porque sobra ancho. En mobile
           los 150px reservados a la derecha (línea ~261, para que el h1 no
           quede debajo del botón de volver al escritorio que superpone la
           página wrapper) se comen casi la mitad del ancho disponible — el
           título queda apretado en una columna angosta a la izquierda,
           envuelve en muchas líneas, y esos 150px quedan en blanco porque
           nada los ocupa. Se apilan verticalmente en vez de compartir la
           fila, así el h1 recupera el ancho completo. */
        .titulo-row {
          flex-direction: column;
          align-items: flex-start;
          padding-right: 0 !important;
        }
        .dashboard-title { font-size: 2rem !important; line-height: 1.2 !important; }
        .dashboard-subtitle { font-size: 1.1rem !important; }
      }

      /* Objetivos tactiles: por tipo de dispositivo, no por ancho — mismo
         criterio que ya usa el resto del sitio (static/style.css,
         ultimatum_play.html) para las apps del escritorio BabelOS. */
      @media (pointer: coarse), (hover: none) {
        .btn, .form-control, .selectize-input { min-height: 44px; }
        .preset-buttons .btn { min-height: 40px; }
        /* sliderInput (ion.rangeSlider): thumb chico por defecto. */
        .irs-handle { width: 26px !important; height: 26px !important; top: 22px !important; }
        .irs-line, .irs-bar { height: 6px !important; }
      }
      /* === LOADER DE CARGA (puntos) ===
         Aparece sobre cualquier salida (grafico, tabla, tarjeta, texto)
         mientras Shiny la recalcula porque cambio una palabra, la fecha, la
         seccion, el medio u otro filtro. El JS de mas abajo inserta el
         marcado (section.dots-container con 5 div.dot) dentro de la salida
         cuando Shiny le pone la clase 'recalculating' y la carga dura mas
         de 200 ms, y lo quita cuando Shiny se la saca.
         Las reglas .dots-container, .dot y @keyframes pulse son las de
         Uiverse.io, tal cual: */
      /* From Uiverse.io by adamgiebl */
      .dots-container {
        display: flex;
        align-items: center;
        justify-content: center;
        height: 100%;
        width: 100%;
      }

      .dot {
        height: 20px;
        width: 20px;
        margin-right: 10px;
        border-radius: 10px;
        background-color: #b3d4fc;
        animation: pulse 1.5s infinite ease-in-out;
      }

      .dot:last-child {
        margin-right: 0;
      }

      .dot:nth-child(1) {
        animation-delay: -0.3s;
      }

      .dot:nth-child(2) {
        animation-delay: -0.1s;
      }

      .dot:nth-child(3) {
        animation-delay: 0.1s;
      }

      @keyframes pulse {
        0% {
          transform: scale(0.8);
          background-color: #b3d4fc;
          box-shadow: 0 0 0 0 rgba(178, 212, 252, 0.7);
        }

        50% {
          transform: scale(1.2);
          background-color: #6793fb;
          box-shadow: 0 0 0 10px rgba(178, 212, 252, 0);
        }

        100% {
          transform: scale(0.8);
          background-color: #b3d4fc;
          box-shadow: 0 0 0 0 rgba(178, 212, 252, 0.7);
        }
      }

      /* Capa que cubre la salida mientras carga. Shiny por defecto deja la
         salida al 30% de opacidad; aqui se deja al 100% y es la capa blanca
         la que atenua el contenido viejo, para que los puntos se vean con
         su color real. min-height da espacio a los puntos en salidas
         chicas o todavia vacias (primera carga). */
      .shiny-bound-output.carga-visible {
        position: relative;
        min-height: 64px;
        opacity: 1 !important;
      }
      .carga-overlay {
        position: absolute;
        inset: 0;
        z-index: 1002; /* sobre la barra de herramientas de Plotly (1001) */
        background: rgba(255,255,255,0.75);
        border-radius: inherit;
        pointer-events: none;
      }
      /* En salidas altas (tabla de noticias, graficos de 700px) los puntos
         quedan en la parte de arriba, a la vista, y no al medio. */
      .carga-overlay > .dots-container { max-height: 320px; }
      /* Si una salida que carga contiene otra que tambien carga (p. ej.
         el bloque de Sentimiento con sus graficos), se ve un solo loader. */
      .carga-visible .carga-visible > .carga-overlay { display: none; }
    ")),
    tags$script(HTML("
      (function() {
        // El dashboard SIEMPRE corre dentro de un iframe (tanto embebido en
        // el escritorio como en su pestaña standalone), asi que
        // window.self === window.top nunca distingue los dos casos aqui —
        // a diferencia de otras apps del sitio. La pestaña standalone
        // (templates/noticias_standalone.html) le agrega '?standalone=1' a
        // la URL del iframe para marcar la diferencia.
        var params = new URLSearchParams(window.location.search);
        if (params.get('standalone') === '1') {
          document.documentElement.classList.add('standalone');
        }
      })();

      // === LOADER DE CARGA (puntos) ===
      // Shiny marca con la clase 'recalculating' cada salida que esta
      // calculando: al cargar la pagina, al cambiar un filtro (palabra,
      // fecha, seccion, medio...) y al abrir una pestaña cuyas salidas
      // estaban en pausa. Se observa esa clase (en vez de los eventos
      // shiny:outputinvalidated / shiny:value) porque es lo que Shiny
      // mantiene al dia en todos los casos, incluida la primera carga y las
      // salidas que terminan sin valor nuevo (req(), error).
      (function() {
        var RETARDO_MS = 200; // cargas mas cortas no muestran el loader

        // Mismo marcado que el loader de Uiverse.io (adamgiebl):
        // section.dots-container con 5 div.dot, dentro de una capa.
        function crearCapa() {
          var capa = document.createElement('div');
          capa.className = 'carga-overlay';
          capa.setAttribute('aria-hidden', 'true');
          var puntos = document.createElement('section');
          puntos.className = 'dots-container';
          for (var i = 0; i < 5; i++) {
            var punto = document.createElement('div');
            punto.className = 'dot';
            puntos.appendChild(punto);
          }
          capa.appendChild(puntos);
          return capa;
        }

        function mostrar(el) {
          el.__cargaTimer = null;
          if (!el.classList.contains('recalculating')) return;
          if (!document.documentElement.contains(el)) return;
          el.classList.add('carga-visible');
          el.setAttribute('aria-busy', 'true');
          var hijos = el.children;
          for (var i = 0; i < hijos.length; i++) {
            if (hijos[i].classList.contains('carga-overlay')) return;
          }
          el.appendChild(crearCapa());
        }

        function ocultar(el) {
          if (el.__cargaTimer) {
            clearTimeout(el.__cargaTimer);
            el.__cargaTimer = null;
          }
          if (!el.classList.contains('carga-visible')) return;
          el.classList.remove('carga-visible');
          el.removeAttribute('aria-busy');
          var hijos = Array.prototype.slice.call(el.children);
          hijos.forEach(function(h) {
            if (h.classList.contains('carga-overlay')) el.removeChild(h);
          });
        }

        function revisar(el) {
          if (el.classList.contains('recalculating')) {
            if (!el.__cargaTimer && !el.classList.contains('carga-visible')) {
              el.__cargaTimer = setTimeout(function() { mostrar(el); }, RETARDO_MS);
            }
          } else {
            ocultar(el);
          }
        }

        function teniaRecalc(clases) {
          return (' ' + (clases || '').replace(/\\s+/g, ' ') + ' ').indexOf(' recalculating ') !== -1;
        }
        new MutationObserver(function(cambios) {
          for (var i = 0; i < cambios.length; i++) {
            var el = cambios[i].target;
            if (!el.classList) continue;
            var antes = teniaRecalc(cambios[i].oldValue);
            var ahora = el.classList.contains('recalculating');
            if (antes !== ahora) revisar(el);
          }
        }).observe(document.documentElement, {
          subtree: true,
          attributes: true,
          attributeFilter: ['class'],
          attributeOldValue: true
        });
      })();
    "))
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
