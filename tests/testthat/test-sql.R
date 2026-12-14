test_that("marcadores numera los parámetros desde el valor pedido", {
  expect_identical(marcadores(3L, 3L), "$3, $4, $5")
  expect_identical(marcadores(1L, 1L), "$1")
  expect_identical(marcadores(6L + 2L, 2L), "$8, $9")
})

test_that("patron_prefijo_like escapa comodines y barra invertida", {
  expect_identical(patron_prefijo_like("boric"), "boric%")
  expect_identical(patron_prefijo_like("50%"), "50\\%%")
  expect_identical(patron_prefijo_like("a_b"), "a\\_b%")
  expect_identical(patron_prefijo_like("c:\\x"), "c:\\\\x%")
  expect_identical(patron_prefijo_like("O'Higgins"), "O'Higgins%")
})

test_that("patron_palabra_regex busca la palabra entera y escapa la regex", {
  expect_identical(patron_palabra_regex("boric"), "\\yboric\\y")
  expect_identical(patron_palabra_regex("a.b"), "\\ya\\.b\\y")
  expect_identical(patron_palabra_regex("(x)"), "\\y\\(x\\)\\y")
  expect_identical(patron_palabra_regex("a\\b"), "\\ya\\\\b\\y")
  expect_identical(patron_palabra_regex("1+1?"), "\\y1\\+1\\?\\y")
})

test_that("validar_statement_timeout solo deja pasar duraciones simples", {
  expect_identical(validar_statement_timeout("30s"), "30s")
  expect_identical(validar_statement_timeout("1500ms"), "1500ms")
  expect_identical(validar_statement_timeout("2min"), "2min")
  expect_identical(validar_statement_timeout("45"), "45")
  expect_identical(validar_statement_timeout(""), "30s")
  expect_identical(validar_statement_timeout("1s'; DROP TABLE noticias; --"), "30s")
  expect_identical(validar_statement_timeout(NA_character_), "30s")
  expect_identical(validar_statement_timeout(c("1s", "2s")), "30s")
  expect_identical(validar_statement_timeout("x", defecto = "5s"), "5s")
})
