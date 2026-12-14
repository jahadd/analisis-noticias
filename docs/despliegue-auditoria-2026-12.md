# Despliegue de la auditoría de diciembre 2026 (dashboard de noticias)

Esta rama (`agente/claude/auditoria`, PR #40) trae la auditoría del dashboard y
los roles separados:

- La tabla ya no permite inyectar HTML (XSS), los textos que pasan a JavaScript
  van escapados, los errores internos no se muestran, las consultas tienen
  `statement_timeout`, la búsqueda espera a que termines de escribir y escapa
  `%`, `_` y `\`, y `postMessage` comprueba el origen.
- El dashboard lee con `PGUSER_NOTICIAS_LECTURA` (solo lectura) y guarda la
  telemetría con `PGUSER_NOTICIAS_TELEMETRIA` (solo inserta). Si esas variables
  están vacías, usa `PGUSER_NOTICIAS` como antes.
- Ya no crea las vistas `terminos_unificados_*` al arrancar: las crea la
  migración `noticias/0004` de Paginaweb.

## Orden

Desplegar **después** de Paginaweb (rama `agente/claude/auditoria`, PR #142),
con la migración `noticias/0004` ya aplicada. Sin esa migración, el dashboard
nuevo no encuentra sus vistas. Ver `docs/despliegue-auditoria-2026-12.md` en
Paginaweb.

## Antes de desplegar

R no se pudo ejecutar durante la auditoría. Conviene abrir el dashboard en local
o en el servidor y buscar un texto con comilla, `%` y barra invertida antes de
dejarlo en producción.

## Pasos en el servidor

El dashboard se construye desde la carpeta `noticias/` dentro de Paginaweb, que
es un checkout de este repo.

1. Mezclar el PR #40 a `main` en GitHub.
2. Actualizar el código y reconstruir el servicio `shiny`:

```bash
cd /opt/babelos/Paginaweb/noticias
git status --short     # no debe haber cambios locales ajenos
git rev-parse HEAD     # anotar: es el punto para volver atrás
git pull --ff-only
cd /opt/babelos/Paginaweb
docker compose build shiny
docker compose up -d --no-deps shiny
docker compose logs --tail=50 shiny
```

## Activar los roles (opcional, cuando quieras)

1. Darles clave y login, como dice "Roles del dashboard de noticias (0004)" en
   `migrations/README.md` de Paginaweb.
2. En `/opt/babelos/Paginaweb/.env`, completar `PGUSER_NOTICIAS_LECTURA`,
   `PGPASSWORD_NOTICIAS_LECTURA`, `PGUSER_NOTICIAS_TELEMETRIA` y
   `PGPASSWORD_NOTICIAS_TELEMETRIA`.
3. Recrear el servicio: `docker compose up -d --no-deps shiny`.

## Comprobar

- El dashboard abre y muestra datos.
- La búsqueda con comilla, `%` y barra invertida no da error.
- La telemetría sigue llegando: contar filas antes y después de usar el dashboard.

```bash
docker compose exec postgres sh -c 'psql -U "$POSTGRES_USER" -d "$POSTGRES_DB" -c "SELECT count(*) FROM noticias_interacciones"'
```

## Volver atrás

```bash
cd /opt/babelos/Paginaweb/noticias
git checkout <commit anotado>
cd /opt/babelos/Paginaweb
docker compose build shiny
docker compose up -d --no-deps shiny
```

El dashboard anterior vuelve a crear las vistas con `CREATE OR REPLACE`, así que
convive con la migración 0004.
