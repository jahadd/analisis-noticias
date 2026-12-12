# Alias de términos para filtrar titulares por las palabras de la barra.
#
# La barra de palabras muestra términos ya normalizados por
# analisis/run_analisis_titulos.R: apellidos sueltos pasan a un nombre
# canónico ("boric" -> "Gabriel Boric"), variantes pasan a un lema
# ("delincuentes" -> "delincuencia") y formas con guion pasan a un nombre
# ("colo-colo" -> "Colo Colo"). Para encontrar los titulares que originaron
# un término hay que buscar también esas formas originales.
#
# COPIA de los mapas de analisis/run_analisis_titulos.R: si cambian allá,
# actualizar aquí. La imagen del dashboard solo copia dashboard/, por eso
# no se hace source() del script de análisis.

TOKEN_A_CANONICO <- c(
  # Presidentes y expresidentes de Chile
  "boric"       = "Gabriel Boric",
  "piñera"      = "Sebastián Piñera",
  "pinera"      = "Sebastián Piñera",
  "bachelet"    = "Michelle Bachelet",
  # Candidatos y figuras políticas chilenas
  "matthei"     = "Evelyn Matthei",
  "provoste"    = "Yasna Provoste",
  "desbordes"   = "Mario Desbordes",
  "jadue"       = "Daniel Jadue",
  "tohá"        = "Carolina Tohá",
  "toha"        = "Carolina Tohá",
  "vallejo"     = "Camila Vallejo",
  # kast es ambiguo (José Antonio / Felipe), se mapea al más prominente
  "kast"        = "José Antonio Kast",
  # Líderes internacionales de alta frecuencia en prensa chilena
  "trump"       = "Donald Trump",
  "biden"       = "Joe Biden",
  "putin"       = "Vladimir Putin",
  "zelenski"    = "Volodimir Zelenski",
  "zelensky"    = "Volodimir Zelenski",
  "milei"       = "Javier Milei",
  "bolsonaro"   = "Jair Bolsonaro",
  "lula"        = "Lula da Silva",
  "marcel"      = "Mario Marcel",
  "kaiser"      = "Johannes Kaiser",
  "carter"      = "Rodolfo Carter",
  "orrego"      = "Claudio Orrego",
  "bukele"      = "Nayib Bukele",
  "macron"      = "Emmanuel Macron",
  "meloni"      = "Giorgia Meloni",
  "netanyahu"   = "Benjamin Netanyahu",
  "maduro"      = "Nicolás Maduro",
  "musk"        = "Elon Musk",
  # Abreviaciones de partidos chilenos
  "udi"         = "Unión Demócrata Independiente",
  "ppd"         = "Partido Por la Democracia",
  "pdc"         = "Democracia Cristiana",
  "evópoli"     = "Evolución Política",
  "evopoli"     = "Evolución Política"
)

LEMAS <- c(
  # Seguridad / crimen
  "delincuente"      = "delincuencia",
  "delincuentes"     = "delincuencia",
  "criminal"         = "crimen",
  "criminales"       = "crimen",
  "corrupto"         = "corrupción",
  "corruptos"        = "corrupción",
  "corrupta"         = "corrupción",
  "corruptas"        = "corrupción",
  # Migración
  "migrante"         = "migración",
  "migrantes"        = "migración",
  "migratorio"       = "migración",
  "migratoria"       = "migración",
  # Economía
  "económico"        = "economía",
  "económica"        = "economía",
  "económicos"       = "economía",
  "económicas"       = "economía",
  # Protesta / movilización
  "manifestante"     = "manifestación",
  "manifestantes"    = "manifestación",
  "protestas"        = "protesta",
  # Constitución / proceso constituyente
  "constituyente"    = "constitución",
  "constituyentes"   = "constitución",
  "constitucional"   = "constitución",
  # Pensiones / jubilación
  "pensionado"       = "pensión",
  "pensionados"      = "pensión",
  "pensionada"       = "pensión",
  "pensionadas"      = "pensión",
  # Violencia
  "violento"         = "violencia",
  "violenta"         = "violencia",
  "violentos"        = "violencia",
  "violentas"        = "violencia",
  # Elecciones
  "elecciones"       = "elección",
  "electoral"        = "elección",
  "electorales"      = "elección",
  # Salud / sistema sanitario
  "sanitario"        = "salud",
  "sanitaria"        = "salud",
  "sanitarios"       = "salud",
  "sanitarias"       = "salud",
  # Educación
  "educativo"        = "educación",
  "educativa"        = "educación",
  "educativos"       = "educación",
  "educativas"       = "educación",
  # Sismos
  "terremoto"        = "sismo",
  "terremotos"       = "sismo",
  "sismos"           = "sismo"
)

GUION_A_NOMBRE <- c(
  "estados-unidos" = "Estados Unidos", "reino-unido" = "Reino Unido", "nueva-zelanda" = "Nueva Zelanda",
  "costa-rica" = "Costa Rica", "puerto-rico" = "Puerto Rico", "corea-del-sur" = "Corea del Sur",
  "corea-del-norte" = "Corea del Norte", "emiratos-árabes" = "Emiratos Árabes", "emiratos-arabes" = "Emiratos Árabes",
  "arabia-saudita" = "Arabia Saudita", "guinea-ecuatorial" = "Guinea Ecuatorial", "sierra-leona" = "Sierra Leona",
  "burkina-faso" = "Burkina Faso", "cabo-verde" = "Cabo Verde", "timor-oriental" = "Timor Oriental",
  "sri-lanka" = "Sri Lanka", "papúa-nueva" = "Papúa Nueva", "papua-nueva" = "Papúa Nueva",
  "nueva-guinea" = "Nueva Guinea", "américa-latina" = "América Latina", "america-latina" = "América Latina",
  "medio-oriente" = "Medio Oriente", "naciones-unidas" = "Naciones Unidas", "hong-kong" = "Hong Kong",
  "casa-blanca" = "Casa Blanca", "banco-central" = "Banco Central", "fuerzas-armadas" = "Fuerzas Armadas",
  "derechos-humanos" = "Derechos Humanos", "cruz-roja" = "Cruz Roja", "unión-europea" = "Unión Europea", "union-europea" = "Unión Europea",
  "san-marino" = "San Marino", "ciudad-vaticano" = "Ciudad del Vaticano",
  "poder-judicial" = "Poder Judicial", "tribunal-constitucional" = "Tribunal Constitucional",
  "colo-colo" = "Colo Colo", "bío-bío" = "Bío Bío", "bio-bio" = "Bío Bío",
  "san-antonio" = "San Antonio", "san-bernardo" = "San Bernardo",
  "san-carlos" = "San Carlos", "san-clemente" = "San Clemente",
  "san-cristóbal" = "San Cristóbal", "san-cristobal" = "San Cristóbal",
  "san-esteban" = "San Esteban", "san-fabián" = "San Fabián", "san-fabian" = "San Fabián",
  "san-felipe" = "San Felipe", "san-fernando" = "San Fernando",
  "san-francisco" = "San Francisco", "san-ignacio" = "San Ignacio",
  "san-javier" = "San Javier", "san-joaquín" = "San Joaquín", "san-joaquin" = "San Joaquín",
  "san-josé" = "San José", "san-jose" = "San José",
  "san-juan" = "San Juan", "san-miguel" = "San Miguel",
  "san-nicolás" = "San Nicolás", "san-nicolas" = "San Nicolás",
  "san-pablo" = "San Pablo", "san-pedro" = "San Pedro",
  "san-rafael" = "San Rafael", "san-ramón" = "San Ramón", "san-ramon" = "San Ramón",
  "san-rosendo" = "San Rosendo", "san-vicente" = "San Vicente",
  "santa-bárbara" = "Santa Bárbara", "santa-barbara" = "Santa Bárbara",
  "santa-cruz" = "Santa Cruz", "santa-juana" = "Santa Juana",
  "santa-maría" = "Santa María", "santa-maria" = "Santa María",
  "santa-rosa" = "Santa Rosa", "santo-domingo" = "Santo Domingo",
  "democracia-cristiana" = "Democracia Cristiana",
  "renovación-nacional" = "Renovación Nacional", "renovacion-nacional" = "Renovación Nacional",
  "frente-amplio" = "Frente Amplio",
  "partido-comunista" = "Partido Comunista",
  "partido-socialista" = "Partido Socialista",
  "partido-republicano" = "Partido Republicano",
  "chile-vamos" = "Chile Vamos",
  "apruebo-dignidad" = "Apruebo Dignidad",
  "convergencia-social" = "Convergencia Social"
)

# ------------------------------------------------------------------------------
# Funciones
# ------------------------------------------------------------------------------

SIN_TILDE <- c("á" = "a", "é" = "e", "í" = "i", "ó" = "o", "ú" = "u", "ü" = "u",
               "à" = "a", "è" = "e", "ì" = "i", "ò" = "o", "ù" = "u",
               "ä" = "a", "ë" = "e", "ï" = "i", "ö" = "o",
               "Á" = "a", "É" = "e", "Í" = "i", "Ó" = "o", "Ú" = "u", "Ü" = "u")

# Minúsculas y sin tildes, para comparar formas de un mismo término.
alias_plano <- function(x) {
  x <- tolower(trimws(enc2utf8(as.character(x))))
  # gsub(fixed = TRUE) en vez de chartr(): chartr falla con letras de varios
  # bytes si la sesión de R no corre en un locale UTF-8.
  for (k in seq_along(SIN_TILDE)) x <- gsub(names(SIN_TILDE)[k], SIN_TILDE[[k]], x, fixed = TRUE)
  x
}

# Formas en minúsculas que pueden haber originado un término de la barra:
# el término mismo y las claves de los mapas que apuntan a él.
variantes_termino <- function(termino) {
  base <- alias_plano(termino)
  claves <- function(mapa) names(mapa)[alias_plano(unname(mapa)) == base]
  unique(c(tolower(trimws(termino)), claves(TOKEN_A_CANONICO), claves(LEMAS), claves(GUION_A_NOMBRE)))
}

# Letras que cuentan como parte de una palabra al buscar en titulares. Se
# escriben explícitas en vez de usar \y porque, con una base en collation C,
# PostgreSQL no considera letras las vocales con tilde y \y fallaría en
# términos como "Tohá".
LETRAS_PALABRA <- "a-z0-9áéíóúüñàèìòùäëïöÁÉÍÓÚÜÑÀÈÌÒÙÄËÏÖ"

ESPECIALES_REGEX <- strsplit(".+*?^${}()|[]\\", "", fixed = TRUE)[[1]]

# Una forma como expresión regular de PostgreSQL: cada vocal acepta su forma
# con o sin tilde, y espacios y guiones son intercambiables.
patron_flexible <- function(forma) {
  x <- gsub("[[:space:]-]+", " ", alias_plano(forma))
  clases <- c(a = "[aáàäAÁÀÄ]", e = "[eéèëEÉÈË]", i = "[iíìïIÍÌÏ]",
              o = "[oóòöOÓÒÖ]", u = "[uúùüUÚÙÜ]", "ñ" = "[ñÑ]")
  chars <- strsplit(x, "", fixed = TRUE)[[1]]
  partes <- vapply(chars, function(ch) {
    if (ch %in% names(clases)) clases[[ch]]
    else if (ch == " ") "[[:space:]-]+"
    else if (ch %in% ESPECIALES_REGEX) paste0("\\", ch)
    else ch
  }, character(1), USE.NAMES = FALSE)
  paste(partes, collapse = "")
}

# Patrón para `titulo ~* patron` que encuentra titulares con CUALQUIERA de los
# términos (o sus variantes). NULL si no hay términos.
patron_titulares <- function(terminos) {
  terminos <- terminos[!is.na(terminos) & nzchar(trimws(terminos))]
  if (length(terminos) == 0L) return(NULL)
  formas <- unique(unlist(lapply(terminos, variantes_termino), use.names = FALSE))
  formas <- formas[order(-nchar(formas))]
  alternativas <- unique(vapply(formas, patron_flexible, character(1), USE.NAMES = FALSE))
  sprintf("(^|[^%s])(%s)($|[^%s])", LETRAS_PALABRA, paste(alternativas, collapse = "|"), LETRAS_PALABRA)
}
