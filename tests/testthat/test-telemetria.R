test_that("telemetria_valor deja una sola cadena recortada", {
  expect_identical(telemetria_valor(NULL), NA_character_)
  expect_identical(telemetria_valor(character(0)), NA_character_)
  expect_identical(telemetria_valor(NA), NA_character_)
  expect_identical(telemetria_valor("tendencias"), "tendencias")
  expect_identical(telemetria_valor(5L), "5")
  expect_identical(telemetria_valor(0.8), "0.8")
  expect_identical(telemetria_valor(c("a", "b")), "a, b")
  expect_identical(telemetria_valor(list("a", 1L)), "a, 1")
  expect_identical(nchar(telemetria_valor(strrep("x", 1000))), TELEMETRIA_MAX_VALOR)
  expect_identical(telemetria_valor(strrep("\u00e1", 30), 10L), strrep("\u00e1", 10))
})

test_that("nuevo_limitador respeta el tope por ventana y el total", {
  ahora <- 0
  reloj <- function() ahora
  limite <- nuevo_limitador(max_por_ventana = 2, ventana_segundos = 60,
                            max_total = 3, reloj = reloj)
  expect_true(limite())
  expect_true(limite())
  expect_false(limite())
  ahora <- 61
  expect_true(limite())
  ahora <- 500
  expect_false(limite())
})

test_that("un evento rechazado no cuenta para la ventana", {
  ahora <- 0
  limite <- nuevo_limitador(max_por_ventana = 1, ventana_segundos = 10,
                            reloj = function() ahora)
  expect_true(limite())
  ahora <- 5
  expect_false(limite())
  ahora <- 10.5
  expect_true(limite())
})

test_that("los topes de telemetría son positivos y caben en la columna tipo", {
  expect_true(TELEMETRIA_MAX_TIPO == 40L)
  expect_true(TELEMETRIA_MAX_SESION_MINUTO < TELEMETRIA_MAX_PROCESO_MINUTO)
  expect_true(TELEMETRIA_MAX_SESION_TOTAL > TELEMETRIA_MAX_SESION_MINUTO)
})

test_that("admitir_evento solo cuenta el evento si todos los topes lo admiten", {
  ahora <- 0
  reloj <- function() ahora
  sesion <- nuevo_limitador(max_por_ventana = 5, ventana_segundos = 60, max_total = 2, reloj = reloj)
  proceso <- nuevo_limitador(max_por_ventana = 1, ventana_segundos = 60, reloj = reloj)
  expect_true(admitir_evento(sesion, proceso))
  # El proceso está lleno: se rechaza y la sesión no gasta su cupo.
  expect_false(admitir_evento(sesion, proceso))
  expect_false(admitir_evento(sesion, proceso))
  ahora <- 61
  expect_true(admitir_evento(sesion, proceso))
  ahora <- 200
  # Ahora la sesión llegó a su total de 2: el proceso no gasta cupo.
  expect_false(admitir_evento(sesion, proceso))
  expect_true(proceso(solo_consultar = TRUE))
})

test_that("solo_consultar no cuenta el evento", {
  limite <- nuevo_limitador(max_por_ventana = 1, reloj = function() 0)
  expect_true(limite(solo_consultar = TRUE))
  expect_true(limite(solo_consultar = TRUE))
  expect_true(limite())
  expect_false(limite(solo_consultar = TRUE))
})
