test_that("el proveedor de pool reintenta si la creación falla", {
  intentos <- 0L
  arriba <- FALSE
  proveedor <- nuevo_proveedor_pool(function() {
    intentos <<- intentos + 1L
    if (!arriba) stop("could not connect to server: Connection refused")
    "pool"
  })
  expect_null(proveedor$actual())
  expect_error(proveedor$obtener(), "could not connect")
  expect_null(proveedor$actual())
  arriba <- TRUE
  expect_identical(proveedor$obtener(), "pool")
  expect_identical(proveedor$obtener(), "pool")
  expect_identical(intentos, 2L)
})

test_that("base_responde es FALSE con una conexión que falla y TRUE con una que contesta", {
  expect_false(base_responde(function() stop("could not connect to server")))
  expect_true(base_responde(function() "conexion", consultar = function(con, sql) data.frame(x = 1L)))
  expect_false(base_responde(function() "conexion", consultar = function(con, sql) stop("server closed the connection")))
})

test_that("base_responde es FALSE con una conexión real a un puerto sin PostgreSQL", {
  skip_if_not_installed("RPostgres")
  conectar <- function() {
    DBI::dbConnect(RPostgres::Postgres(), host = "127.0.0.1", port = 1L,
                   user = "nadie", password = "nada", dbname = "nada", connect_timeout = "2")
  }
  expect_false(base_responde(conectar))
})

test_that("el vigilante solo vuelve a preguntar después del intervalo", {
  t <- 0
  respuestas <- c(FALSE, TRUE)
  preguntas <- 0L
  vigilante <- nuevo_vigilante_base(function() {
    preguntas <<- preguntas + 1L
    respuestas[[preguntas]]
  }, intervalo = 15, reloj = function() t)
  expect_false(vigilante$caida())
  expect_false(vigilante$comprobar())
  expect_true(vigilante$caida())
  t <- 10
  expect_false(vigilante$comprobar())
  expect_identical(preguntas, 1L)
  t <- 15
  expect_true(vigilante$comprobar())
  expect_false(vigilante$caida())
  expect_identical(preguntas, 2L)
  expect_identical(vigilante$intervalo, 15)
})

test_that("una respuesta que no es TRUE o un error cuentan como base caída", {
  vigilante <- nuevo_vigilante_base(function() stop("timeout"), intervalo = 1)
  expect_false(vigilante$comprobar(forzar = TRUE))
  vigilante <- nuevo_vigilante_base(function() NA, intervalo = 1)
  expect_false(vigilante$comprobar(forzar = TRUE))
})

test_that("con la base caída la consulta termina en silencio y avisa una vez", {
  vigilante <- nuevo_vigilante_base(function() FALSE, intervalo = 15)
  avisos <- 0L
  error <- tryCatch(
    consulta_protegida(function() stop("could not connect to server"), vigilante,
                       al_caer = function() avisos <<- avisos + 1L),
    error = identity
  )
  expect_s3_class(error, "shiny.silent.error")
  expect_identical(avisos, 1L)
  expect_true(vigilante$caida())
})

test_that("un error de la consulta con la base arriba se propaga igual que antes", {
  vigilante <- nuevo_vigilante_base(function() TRUE, intervalo = 15)
  avisos <- 0L
  error <- tryCatch(
    consulta_protegida(function() stop("syntax error at or near FROM"), vigilante,
                       al_caer = function() avisos <<- avisos + 1L),
    error = identity
  )
  expect_match(conditionMessage(error), "syntax error")
  expect_false(inherits(error, "shiny.silent.error"))
  expect_identical(avisos, 0L)
  expect_false(vigilante$caida())
})

test_that("un req() dentro de la consulta pasa sin preguntar a la base", {
  preguntas <- 0L
  vigilante <- nuevo_vigilante_base(function() {
    preguntas <<- preguntas + 1L
    TRUE
  }, intervalo = 15)
  error <- tryCatch(consulta_protegida(function() shiny::req(FALSE), vigilante, function() NULL),
                    error = identity)
  expect_s3_class(error, "shiny.silent.error")
  expect_identical(preguntas, 0L)
})

test_that("la base cae y vuelve sin reiniciar el proceso", {
  t <- 0
  arriba <- FALSE
  proveedor <- nuevo_proveedor_pool(function() {
    if (!arriba) stop("could not connect to server")
    "pool"
  })
  vigilante <- nuevo_vigilante_base(function() base_responde(proveedor$obtener,
                                                             consultar = function(con, sql) 1L),
                                    intervalo = 15, reloj = function() t)
  consulta <- function() paste("datos de", proveedor$obtener())

  error <- tryCatch(consulta_protegida(consulta, vigilante, function() NULL), error = identity)
  expect_s3_class(error, "shiny.silent.error")
  expect_true(vigilante$caida())

  arriba <- TRUE
  expect_false(vigilante$comprobar())
  t <- 20
  expect_true(vigilante$comprobar())
  expect_identical(consulta_protegida(consulta, vigilante, function() stop("no debería caer")),
                   "datos de pool")
})

test_that("el aviso de base caída está en español y en inglés", {
  aviso_es <- as.character(aviso_base_caida(function(k) i18n_tr(k, "es")))
  aviso_en <- as.character(aviso_base_caida(function(k) i18n_tr(k, "en")))
  expect_match(aviso_es, "base de datos", fixed = TRUE)
  expect_match(aviso_en, "database", fixed = TRUE)
  expect_match(aviso_es, "role=\"alert\"", fixed = TRUE)
  expect_false(grepl("db.unavailable", aviso_es, fixed = TRUE))
  expect_false(grepl("db.unavailable", aviso_en, fixed = TRUE))
})
