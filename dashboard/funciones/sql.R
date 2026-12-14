# Utilidades para armar consultas parametrizadas.

# "$3, $4, $5": marcadores de parámetros desde `desde`, `n` en total.
marcadores <- function(desde, n) {
  paste(sprintf("$%d", seq(desde, length.out = n)), collapse = ", ")
}

# Texto para LIKE/ILIKE "empieza con": escapa \, % y _ y agrega %.
patron_prefijo_like <- function(texto) {
  escapado <- gsub("\\", "\\\\", texto, fixed = TRUE)
  escapado <- gsub("%", "\\%", escapado, fixed = TRUE)
  escapado <- gsub("_", "\\_", escapado, fixed = TRUE)
  paste0(escapado, "%")
}

# Expresión regular de PostgreSQL que busca `texto` como palabra entera
# (\y = borde de palabra), con los caracteres especiales escapados.
patron_palabra_regex <- function(texto) {
  escapado <- gsub("([.+*?\\[\\](){}|^$\\\\])", "\\\\\\1", texto, perl = TRUE)
  paste0("\\y", escapado, "\\y")
}

# statement_timeout se interpola en un SET (no admite parámetros), así que
# solo se acepta un número con unidad opcional ms, s o min.
validar_statement_timeout <- function(valor, defecto = "30s") {
  if (length(valor) == 1L && !is.na(valor) && grepl("^[0-9]+(ms|s|min)?$", valor)) valor else defecto
}
