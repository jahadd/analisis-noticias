# Carga los archivos del dashboard que definen funciones puras. testthat
# corre los archivos con el directorio de trabajo en tests/testthat.
raiz_repo <- normalizePath(file.path(testthat::test_path(), "..", ".."))
dashboard <- file.path(raiz_repo, "dashboard")
for (archivo in c("funciones/sql.R", "funciones/cache.R", "funciones/telemetria.R",
                  "funciones/formato.R", "funciones/base_datos.R",
                  "i18n.R", "terminos_alias.R")) {
  source(file.path(dashboard, archivo), encoding = "UTF-8")
}
rm(archivo)
