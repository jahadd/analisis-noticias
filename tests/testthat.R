# Pruebas de las funciones puras del dashboard y del pipeline.
# Uso, desde la raíz del repo: Rscript tests/testthat.R
library(testthat)
resultado <- testthat::test_dir("tests/testthat", reporter = c("summary", "fail"), stop_on_failure = TRUE)
