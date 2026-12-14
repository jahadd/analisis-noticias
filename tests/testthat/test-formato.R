test_that("es_tono acepta solo los tres tonos", {
  expect_true(es_tono("positivo"))
  expect_true(es_tono("neutral"))
  expect_true(es_tono("negativo"))
  expect_false(es_tono("__clear__"))
  expect_false(es_tono("todos"))
  expect_false(es_tono(c("positivo", "neutral")))
  expect_false(es_tono(NA_character_))
  expect_false(es_tono(1))
  expect_false(es_tono(NULL))
})

rango <- function(desde, hasta) {
  desde <- as.Date(desde)
  hasta <- as.Date(hasta)
  anos <- as.numeric(difftime(hasta, desde, units = "days")) / 365.25
  list(start = desde, end = hasta, anos = anos, por_ano = anos > 2)
}

test_that("gran_tiempo elige día, mes o año según el rango", {
  expect_identical(gran_tiempo(rango("2025-01-01", "2025-01-08")), "day")
  expect_identical(gran_tiempo(rango("2025-01-01", "2025-03-04")), "day")
  expect_identical(gran_tiempo(rango("2025-01-01", "2025-03-05")), "month")
  expect_identical(gran_tiempo(rango("2024-01-01", "2025-01-01")), "month")
  expect_identical(gran_tiempo(rango("2018-01-01", "2025-01-01")), "year")
})

test_that("nombres_medios traduce los conocidos y deja los demás", {
  expect_identical(nombres_medios(c("emol", "biobio", "nuevo_medio")),
                   c("Emol", "Radio B\u00edoB\u00edo", "nuevo_medio"))
  expect_identical(nombres_medios(character(0)), character(0))
})

test_that("leer_fecha acepta ISO y día/mes/año, y no falla con basura", {
  expect_identical(leer_fecha("2025-01-31"), as.Date("2025-01-31"))
  expect_identical(leer_fecha(as.Date("2025-01-31")), as.Date("2025-01-31"))
  expect_identical(leer_fecha("31/01/2025"), as.Date("2025-01-31"))
  expect_identical(leer_fecha("5/1/2025"), as.Date("2025-01-05"))
  expect_identical(leer_fecha("2025/01/31"), as.Date("2025-01-31"))
  expect_true(is.na(leer_fecha("no es fecha")))
  expect_true(is.na(leer_fecha(NA)))
  expect_true(is.na(leer_fecha(character(0))))
})
