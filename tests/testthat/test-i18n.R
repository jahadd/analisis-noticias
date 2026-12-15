test_that("cada clave tiene texto en español y en inglés", {
  sin_par <- Filter(function(e) !all(c("es", "en") %in% names(e)), i18n_strings)
  expect_length(sin_par, 0L)
  expect_false(anyDuplicated(names(i18n_strings)) > 0L)
})

test_that("español e inglés tienen los mismos marcadores de sprintf", {
  marcas <- function(x) {
    x <- gsub("%%", "", x, fixed = TRUE)
    sort(regmatches(x, gregexpr("%[0-9.]*[sd]", x))[[1]])
  }
  distintos <- Filter(function(e) !identical(marcas(e$es), marcas(e$en)), i18n_strings)
  expect_length(distintos, 0L)
})

test_that("las claves que usa el dashboard existen en el catálogo", {
  archivos <- list.files(dashboard, pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  archivos <- archivos[!grepl("/renv/", archivos, fixed = TRUE)]
  codigo <- unlist(lapply(archivos, readLines, encoding = "UTF-8", warn = FALSE))
  usadas <- unlist(regmatches(codigo, gregexpr("(?<![A-Za-z0-9_.])(i18n_)?tr\\(\"[^\"]+\"", codigo, perl = TRUE)))
  claves <- unique(sub("\"$", "", sub("^(i18n_)?tr\\(\"", "", usadas)))
  expect_gt(length(claves), 50L)
  expect_identical(setdiff(claves, names(i18n_strings)), character(0))
})

test_that("i18n_tr cae al español y a la clave", {
  expect_identical(i18n_tr("tab.medios", "en"), i18n_strings[["tab.medios"]][["en"]])
  expect_identical(i18n_tr("tab.medios", "fr"), i18n_strings[["tab.medios"]][["es"]])
  expect_identical(i18n_tr("no.existe", "es"), "no.existe")
})

test_that("el idioma del primer render sale solo de la cookie y solo es o en", {
  expect_identical(i18n_lang_from_request(list()), "es")
  expect_identical(i18n_lang_from_request(list(HTTP_COOKIE = "a=1; babelos_lang=en")), "en")
  expect_identical(i18n_lang_from_request(list(HTTP_COOKIE = "babelos_lang=en';alert(1)//")), "es")
  expect_identical(i18n_lang_from_request(list(HTTP_COOKIE = "babelos_lang=fr")), "es")
})
