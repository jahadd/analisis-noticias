test_that("alias_plano quita espacios, mayúsculas y tildes", {
  expect_identical(alias_plano("  Toh\u00e1 "), "toha")
  expect_identical(alias_plano("\u00c1NGEL"), "angel")
})

test_that("patron_titulares es NULL sin términos", {
  expect_null(patron_titulares(character(0)))
  expect_null(patron_titulares(c("", NA, "  ")))
})

test_that("patron_titulares incluye las formas originales del término", {
  p <- patron_titulares("Gabriel Boric")
  expect_match(p, "b[o\u00f3\u00f2\u00f6O\u00d3\u00d2\u00d6]r[i\u00ed\u00ec\u00efI\u00cd\u00cc\u00cf]c", fixed = TRUE)
  expect_true(grepl(p, "Boric anuncia reformas", perl = TRUE, ignore.case = TRUE))
  expect_true(grepl(p, "Presidente Gabriel Boric viaja", perl = TRUE, ignore.case = TRUE))
  expect_false(grepl(p, "Boricua gana", perl = TRUE, ignore.case = TRUE))
})

test_that("patron_flexible escapa los caracteres especiales", {
  expect_identical(patron_flexible("c++"), "c\\+\\+")
  expect_identical(patron_flexible("a b"), "[a\u00e1\u00e0\u00e4A\u00c1\u00c0\u00c4][[:space:]-]+b")
})
