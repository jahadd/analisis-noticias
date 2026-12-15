# Dashboard Shiny

Aplicación Shiny que consulta las tablas de agregados y `noticias` (solo
lectura; la telemetría va a `noticias_interacciones` con un rol que solo
inserta). Dependencias R: `shiny`, `plotly`, `pool`, `DBI`, `RPostgres`,
`ggplot2`, `dplyr`, `igraph` (y `cachem`, `rlang`, `jsonlite`, `htmltools`,
que vienen con `shiny`). Opcionales: `httr2`, `ragnar`, `proxy`, `SnowballC`.

Incluye pestañas **Conceptos** (términos, evolución, top 30, buscador, últimas
noticias), **Volumen de noticias** (gráficos por medio) y sección **Insights**
(las imágenes están en `www/`).

## Archivos

| Archivo | Qué contiene |
|---|---|
| `app.R` | Carga paquetes y archivos, y arma `shinyApp(ui, server)`. |
| `config/conexion.R` | Lectura de `.env`, variables de entorno, pools de conexión, caché y tope de telemetría del proceso. |
| `funciones/` | Funciones puras, con pruebas en `../tests/testthat/`: SQL (`sql.R`), caché de consultas (`cache.R`), topes de telemetría (`telemetria.R`), formato y nombres de medios (`formato.R`), base caída (`base_datos.R`). |
| `ui/recursos.R` | JS y CSS fijos de la página. |
| `ui/ui.R` | La interfaz (`ui <- function(request)`). |
| `servidor/01_*.R` … `11_*.R` | El cuerpo de `server`, en el orden original. Cada archivo se carga con `source(..., local = TRUE)` dentro de `server`, así que comparte el entorno de la sesión igual que si estuviera escrito ahí. |
| `i18n.R`, `terminos_alias.R`, `../stopwords.R` | Textos en español e inglés, alias de términos y stopwords (compartidas con el pipeline). |

No se usa la carpeta `R/`, porque Shiny la cargaría sola antes de `app.R`.

## Variables de entorno

| Variable | Uso | Por defecto |
|---|---|---|
| `PGHOST`, `PGPORT` | Servidor PostgreSQL. | `localhost`, `5432` |
| `PGDATABASE_NOTICIAS` (o `PGDATABASE`) | Base de datos. | `noticias_chile` |
| `PGUSER_NOTICIAS` / `PGPASSWORD_NOTICIAS` (o `PGUSER` / `PGPASSWORD`) | Usuario si no hay rol de lectura. | `noticias` / sin valor |
| `PGUSER_NOTICIAS_LECTURA` / `PGPASSWORD_NOTICIAS_LECTURA` | Usuario de solo lectura (rol `noticias_lectura`, migración 0004). | sin valor: usa el de arriba |
| `PGUSER_NOTICIAS_TELEMETRIA` / `PGPASSWORD_NOTICIAS_TELEMETRIA` | Usuario que solo inserta telemetría (rol `noticias_telemetria`). | sin valor: usa `PGUSER_NOTICIAS` |
| `PG_STATEMENT_TIMEOUT` | Tiempo máximo de cada consulta (`30s`, `500ms`, `2min`). Un valor inválido usa el defecto. | `30s` |
| `PG_CONNECT_TIMEOUT` | Segundos de espera al abrir una conexión. | `10` |
| `DASHBOARD_CACHE_SEGUNDOS` | Vida de la caché de consultas compartida entre sesiones; `0` la desactiva. | `600` |
| `DASHBOARD_REINTENTO_BASE_SEGUNDOS` | Con la base caída, cada cuántos segundos se vuelve a preguntar si responde (como mucho una pregunta por intervalo en todo el proceso). | `15` |
| `OLLAMA_HOST` | Servidor Ollama para los embeddings de términos relacionados (opcional, solo con `ragnar`). | `http://localhost:11434` |

Si existe un `.env` en `dashboard/`, en la carpeta de arriba o dos más arriba,
se leen de él las variables de la tabla salvo `OLLAMA_HOST`.

## Ejecutar

Desde la raíz del repositorio:

```bash
export PGPASSWORD='tu_password'
Rscript -e "shiny::runApp('dashboard', port = 3838, host = '0.0.0.0')"
```

Abrir http://localhost:3838

## Comportamiento decidido (diciembre 2026)

- **Caché de 10 minutos.** Las lecturas se guardan 10 minutos, compartidas
  entre sesiones (`funciones/cache.R`). Un dato nuevo del pipeline puede tardar
  hasta 10 minutos en verse. Lo decidió Matías; se cambia con
  `DASHBOARD_CACHE_SEGUNDOS`.
- **Búsquedas con `%` y `_`.** En los buscadores de términos, `%`, `_` y `\`
  se buscan como letras, no como comodines de `LIKE`
  (`patron_prefijo_like()` en `funciones/sql.R`; prueba en
  `tests/testthat/test-sql.R`). Lo decidió Matías.
- **Base de datos caída.** Si PostgreSQL no responde, al arrancar o a mitad de
  la sesión, arriba aparece el aviso "No pudimos conectar con la base de
  datos…" (o en inglés, según el idioma) en vez del error de Shiny; lo que ya
  estaba en la caché se sigue mostrando. Cuando la base vuelve, los gráficos
  se cargan solos, sin recargar la página ni reiniciar el proceso. Lo decidió
  Matías. Pruebas: `tests/testthat/test-base_datos.R` y cuatro pasos del CI
  (base apagada, rol que entra después, reinicio real de PostgreSQL y HTTP 200
  con la base apagada).
- **Telemetría.** Cada valor se guarda recortado a 200 caracteres y la base
  rechaza valores nuevos de más de 1000 (migración 0007). Las filas viejas más
  largas se dejan como están (decisión de Matías); ninguna migración las
  recorta ni las borra (`tests/sql/probar_telemetria_vieja.sh`, en el CI).

Para integración detrás de Nginx u otro proxy, ver [docs/ARCHITECTURE.md](../docs/ARCHITECTURE.md).
