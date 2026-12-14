# Despliegue de la segunda ronda de auditoría (2026-12)

Rama `agente/claude/auditoria-2`. El dashboard se ve igual. Cambia por dentro: app.R dividido en
archivos, caché compartida de consultas, topes de telemetría, esquema versionado y CI.

En el servidor, el checkout está en `/opt/babelos/Paginaweb/noticias` y el contenedor `shiny` lo
construye Paginaweb. Despliega junto con el PR `agente/claude/auditoria-2` de Paginaweb, que trae
las mismas migraciones 0005-0007 en `migrations/noticias/` y el contenedor nuevo.

1. Si algún cron corre el pipeline, detenlo: la migración 0006 bloquea escrituras en `noticias`
   mientras crea el índice de trigramas.
2. `cd /opt/babelos/Paginaweb/noticias && git pull --ff-only`.
3. Migraciones desde Paginaweb (ver su `docs/despliegue-auditoria-2-2026-12.md`, paso 3):
   `migrate.py status --db noticias`, `up --db noticias`, `check --db noticias`.
4. Opcional, como superusuario: `psql -v ON_ERROR_STOP=1 -f tests/sql/esquema_esperado.sql`
   (inserta y borra filas de prueba `tipo='ci_prueba'`).
5. Reconstruir y reiniciar `shiny`:
   `docker compose --profile full build shiny && docker compose --profile full up -d --no-deps shiny`.
6. Volver a activar el cron si lo detuviste.

Variables nuevas, opcionales: `PG_CONNECT_TIMEOUT` (10 s) y `DASHBOARD_CACHE_SEGUNDOS` (600; con 0
se desactiva la caché). `PG_STATEMENT_TIMEOUT` ya existía.

Vuelta atrás: `git checkout <commit anterior>` y repetir el paso 5. Las migraciones no borran datos.
