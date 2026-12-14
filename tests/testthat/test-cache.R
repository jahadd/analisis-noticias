test_that("consulta_con_cache ejecuta una vez por consulta y parámetros", {
  cache <- nueva_cache_consultas(segundos = 60)
  llamadas <- 0L
  ejecutar <- function(sql, params) {
    llamadas <<- llamadas + 1L
    data.frame(n = length(params))
  }
  a <- consulta_con_cache(cache, "SELECT 1", list(1L), ejecutar)
  b <- consulta_con_cache(cache, "SELECT 1", list(1L), ejecutar)
  expect_identical(a, b)
  expect_identical(llamadas, 1L)
  consulta_con_cache(cache, "SELECT 1", list(2L), ejecutar)
  expect_identical(llamadas, 2L)
  consulta_con_cache(cache, "SELECT 2", list(1L), ejecutar)
  expect_identical(llamadas, 3L)
  # mismo valor con otro tipo es otra consulta
  consulta_con_cache(cache, "SELECT 1", list(1), ejecutar)
  expect_identical(llamadas, 4L)
  consulta_con_cache(cache, "SELECT 1", list(as.Date("2025-01-01")), ejecutar)
  consulta_con_cache(cache, "SELECT 1", list("2025-01-01"), ejecutar)
  expect_identical(llamadas, 6L)
})

test_that("un error no queda guardado", {
  cache <- nueva_cache_consultas(segundos = 60)
  falla <- function(sql, params) stop("sin conexión")
  expect_error(consulta_con_cache(cache, "SELECT 2", NULL, falla), "sin conexión")
  bien <- function(sql, params) data.frame(n = 7L)
  expect_identical(consulta_con_cache(cache, "SELECT 2", NULL, bien)$n, 7L)
})

test_that("con 0 segundos no hay caché", {
  expect_null(nueva_cache_consultas(0))
  expect_null(nueva_cache_consultas(-1))
  expect_null(nueva_cache_consultas(NA_real_))
  llamadas <- 0L
  ejecutar <- function(sql, params) {
    llamadas <<- llamadas + 1L
    llamadas
  }
  consulta_con_cache(NULL, "SELECT 1", NULL, ejecutar)
  consulta_con_cache(NULL, "SELECT 1", NULL, ejecutar)
  expect_identical(llamadas, 2L)
})

test_that("la clave sirve como clave de cachem", {
  expect_match(clave_consulta("SELECT 1", list(1L)), "^[a-z0-9]+$")
})
