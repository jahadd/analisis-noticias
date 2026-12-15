# Funciones puras que usan varias secciones del servidor.

TONOS <- c("positivo", "neutral", "negativo")

# TRUE si `x` es uno de los tonos de sentimiento (lo que manda la barra).
es_tono <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && x %in% TONOS
}

# Granularidad de las series temporales según el rango elegido: diaria hasta 62 días
# (rangos cortos como "últimos 7 días" colapsaban a un solo punto mensual), mensual
# hasta 2 años y anual después (mismo umbral que por_ano). Valores fijos → seguros
# de interpolar en SQL.
gran_tiempo <- function(f) {
  dias <- as.numeric(difftime(f$end, f$start, units = "days"))
  if (dias <= 62) "day" else if (f$por_ano) "year" else "month"
}

NOMBRES_MEDIOS <- c(
  "24horas"="24 Horas","adnradio"="ADN Radio","agricultura"="Agricultura","biobio"="Radio BíoBío",
  "chvnoticias"="CHV Noticias","ciper"="Ciper","cnnchile"="CNN Chile","cooperativa"="Cooperativa",
  "diariofinanciero"="D. Financiero","elciudadano"="El Ciudadano","eldinamo"="El Dínamo",
  "elmostrador"="El Mostrador","elsiglo"="El Siglo","emol"="Emol","exante"="Ex-Ante",
  "lacuarta"="La Cuarta","lahora"="La Hora","lanacion"="La Nación","latercera"="La Tercera",
  "meganoticias"="Meganoticias","publimetro"="Publimetro","radiouchile"="Radio U. de Ch.",
  "t13"="T13","theclinic"="The Clinic","redgol"="RedGol","lasegunda"="La Segunda",
  "eldesconcierto"="El Desconcierto","quintopoder"="El Quinto Poder","izquierdadiario"="La Izquierda Diario")

# Nombre para mostrar de cada medio; los desconocidos quedan como vienen.
nombres_medios <- function(x) { y <- NOMBRES_MEDIOS[x]; y[is.na(y)] <- x[is.na(y)]; unname(y) }

# Fecha de un input de Shiny: ISO (2025-01-31) o día/mes/año (31/01/2025).
# NA si no se puede leer, en vez de un error.
leer_fecha <- function(x) {
  if (length(x) != 1L || is.na(x)) return(as.Date(NA))
  if (inherits(x, "Date")) return(x)
  x <- as.character(x)
  # as.Date() sin formato lee "31/01/2025" como el año 31 (formato %Y/%m/%d),
  # así que día/mes/año se reconoce primero.
  if (grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$", x)) {
    return(as.Date(x, format = "%d/%m/%Y"))
  }
  tryCatch(as.Date(x), error = function(e) as.Date(NA))
}
