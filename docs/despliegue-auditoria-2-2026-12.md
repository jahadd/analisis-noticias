# Despliegue de la segunda ronda de auditoría (2026-12)

Rama `agente/claude/auditoria-2`. El dashboard se ve igual. Cambia por dentro: app.R dividido en
archivos, caché compartida de consultas, topes de telemetría, esquema versionado y CI. Lo único
visible nuevo es el aviso cuando la base de datos no responde (decisión 35, abajo).

## Decisiones de Matías que aplica esta rama

| # | Decisión | Qué quedó |
|---|---|---|
| 32 | Caché del tablero de 10 minutos: sí. | Ya estaba (`dashboard/funciones/cache.R`, `DASHBOARD_CACHE_SEGUNDOS=600`). Un dato nuevo del pipeline puede tardar hasta 10 minutos en verse. Pruebas en `tests/testthat/test-cache.R`. |
| 33 | Revisar las vistas materializadas antes de migrar: sí. | `scripts/comparar_vistas_materializadas.sh` (paso 3 de abajo). Probado en el CI por `tests/sql/probar_comparar_vistas.sh`. |
| 34 | `%` y `_` en las búsquedas se buscan como letras: sí. | Ya estaba (`patron_prefijo_like()` en `dashboard/funciones/sql.R`, prueba en `tests/testthat/test-sql.R`). |
| 35 | Mensaje amable si la base no responde: sí. | Aviso arriba, en español o inglés, en vez del error de Shiny; vuelve solo cuando la base responde, sin reiniciar el proceso (`dashboard/funciones/base_datos.R`). Pruebas en `tests/testthat/test-base_datos.R` y cuatro pasos del CI (base apagada, rol que entra después, reinicio real de PostgreSQL y HTTP 200 con la base apagada). |
| 36 | Telemetría vieja de más de 1000 caracteres: se deja; el tope vale para la nueva. | La migración 0007 es `NOT VALID` y ninguna migración recorta ni borra filas; lo prueba `tests/sql/probar_telemetria_vieja.sh` en el CI. |
| 37 | `clasificacion_terminos`: no se borra. | Ninguna migración ni script del repo la toca; el CI rechaza una migración que la nombre o que borre datos. |

En el servidor, el checkout está en `/opt/babelos/Paginaweb/noticias` y el contenedor `shiny` lo
construye Paginaweb. Despliega junto con el PR `agente/claude/auditoria-2` de Paginaweb, que trae
las mismas migraciones 0005-0007 en `migrations/noticias/` y el contenedor nuevo.

## Pasos

1. Si algún cron corre el pipeline, detenlo: la migración 0006 bloquea escrituras en `noticias`
   mientras crea el índice de trigramas.
2. `cd /opt/babelos/Paginaweb/noticias && git pull --ff-only`.
3. **Antes de migrar, revisa las vistas materializadas** (decisión 33). Solo lee la base; crea y
   borra una base temporal `vistas_ref_<número>` en el mismo servidor:

   ```bash
   cd /opt/babelos/Paginaweb
   PSQL="docker compose exec -T postgres psql -U noticias" \
     noticias/scripts/comparar_vistas_materializadas.sh noticias_chile
   ```

   - `RESULTADO: COINCIDEN` (código 0): sigue con el paso 4. Una vista marcada `NO EXISTE` la
     crea la migración 0005 con la definición del repo; también se puede seguir.
   - `RESULTADO: NO COINCIDEN` (código 1): **no migres**. Guarda la salida (trae el diff) y
     decide qué definición vale. 0005 no cambia una vista que ya existe, pero el repo dejaría de
     describir la base; si vale la del servidor, va a una migración nueva.
   - Código 2: error (conexión o permisos); el mensaje dice qué comando falló.
4. Migraciones desde Paginaweb (ver su `docs/despliegue-auditoria-2-2026-12.md`, paso 3):
   `migrate.py status --db noticias`, `up --db noticias`, `check --db noticias`.
5. Opcional, como superusuario: `psql -v ON_ERROR_STOP=1 -f tests/sql/esquema_esperado.sql`
   (inserta y borra filas de prueba `tipo='ci_prueba'`).
6. Reconstruir y reiniciar `shiny`:
   `docker compose --profile full build shiny && docker compose --profile full up -d --no-deps shiny`.
7. Volver a activar el cron si lo detuviste.
8. Comprobar: abrir el dashboard (los gráficos cargan, sin aviso arriba). En
   `docker compose logs shiny` no deben aparecer líneas `[base]`; si la base se cae, aparece
   `[base] la base de datos no responde` y, al volver, `[base] la base de datos volvió a responder`.

Variables nuevas, opcionales: `PG_CONNECT_TIMEOUT` (10 s), `DASHBOARD_CACHE_SEGUNDOS` (600; con 0
se desactiva la caché) y `DASHBOARD_REINTENTO_BASE_SEGUNDOS` (15: con la base caída, cada cuánto se
vuelve a preguntar si responde). `PG_STATEMENT_TIMEOUT` ya existía. No hay que definir ninguna.

Aviso de base caída: si PostgreSQL no responde, el dashboard muestra arriba "No pudimos conectar
con la base de datos. Los gráficos y tablas se cargarán solos cuando vuelva a responder; no hace
falta recargar la página." (en inglés si el idioma es inglés). Lo que ya estaba en la caché se
sigue viendo. Tras un reinicio de la base el dashboard vuelve solo, normalmente en menos de un
minuto.

Vuelta atrás: `git checkout <commit anterior>` y repetir el paso 6. Las migraciones no borran datos.
