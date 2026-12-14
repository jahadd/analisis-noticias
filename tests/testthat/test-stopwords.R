test_that("STOPWORDS es una lista no vacía de palabras en minúsculas", {
  source(file.path(raiz_repo, "stopwords.R"), local = TRUE, encoding = "UTF-8")
  expect_type(STOPWORDS, "character")
  expect_gt(length(STOPWORDS), 50L)
  expect_identical(STOPWORDS, tolower(trimws(STOPWORDS)))
  expect_false(any(STOPWORDS == ""))
})
