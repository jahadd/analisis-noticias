# Migraciones de la base `noticias_chile`

Archivos `NNNN_descripcion.sql`, en orden. Cada uno es idempotente y ninguno
borra ni reescribe datos: el CI rechaza una migración con `DROP TABLE`,
`DROP MATERIALIZED VIEW`, `DROP VIEW`, `DROP COLUMN`, `TRUNCATE`,
`DELETE FROM`, `UPDATE` o `VALIDATE CONSTRAINT`, o que nombre
`clasificacion_terminos`.

| Versión | Qué hace |
|---|---|
| 0001 | Esquema base (el mismo contenido de `schema.sql`). |
| 0002 | `web_analytics_eventos` (visitas del sitio Flask). |
| 0003 | `noticias_interacciones` (telemetría del dashboard). |
| 0004 | Vistas `terminos_unificados_*` y roles `noticias_lectura` / `noticias_telemetria`. |
| 0005 | Lo que el pipeline creaba a mano: `analisis_cobertura`, `sentimiento_errores`, columnas `confianza` y `prompt_version`, vistas materializadas `mv_terminos_mensuales` y `mv_terminos_por_medio_mensuales`. |
| 0006 | Extensión `pg_trgm` e índice GIN de trigramas en `noticias.titulo`. |
| 0007 | Tope de 1000 caracteres en `noticias_interacciones.valor` (`NOT VALID`: no toca filas viejas). |

## Decisiones de Matías (diciembre 2026)

- **Telemetría vieja de más de 1000 caracteres: se deja.** El tope de 0007 vale
  solo para filas nuevas. Ninguna migración recorta ni borra filas viejas;
  `tests/sql/probar_telemetria_vieja.sh` lo comprueba en el CI (guarda una fila
  de 1500 caracteres, aplica todo dos veces y revisa que sigue igual).
- **`clasificacion_terminos`: no se borra.** La tabla existe solo en producción
  (unos 268 MB, clasificación cara de recomputar). Ninguna migración ni script
  de este repo la crea, la cambia ni la borra (tampoco `vaciar_db.sql`), y el
  CI rechaza una migración que la nombre.
- **Revisar las vistas materializadas antes de migrar: sí.** Ver abajo.

## Vistas materializadas: revisar antes de migrar

0005 crea `mv_terminos_mensuales` y `mv_terminos_por_medio_mensuales` solo si
no existen. En producción se crearon a mano antes de que estuvieran en el
repo, así que su definición puede ser otra. Antes de aplicar migraciones:

```bash
scripts/comparar_vistas_materializadas.sh noticias_chile
```

El script crea una base temporal en el mismo servidor, le aplica estas
migraciones y compara `pg_get_viewdef()` de cada vista con la del servidor.
Escribe `COINCIDE`, `DIFIERE` (con el diff) o `NO EXISTE` por vista y termina
con `RESULTADO: COINCIDEN` (código 0) o `RESULTADO: NO COINCIDEN` (código 1);
2 es un error. No escribe nada en la base revisada y borra la temporal al
terminar. Necesita un usuario que pueda crear bases. Con el PostgreSQL de
Paginaweb, en Docker (su superusuario es `PGUSER_NOTICIAS`, `noticias` por
defecto):

```bash
cd /opt/babelos/Paginaweb
PSQL="docker compose exec -T postgres psql -U noticias" \
  noticias/scripts/comparar_vistas_materializadas.sh noticias_chile
```

Si difieren, no migres: la del servidor es la que refresca el pipeline. Decide
cuál vale y, si es la del servidor, pásala a una migración nueva (y al
esquema que dejan las migraciones). `tests/sql/probar_comparar_vistas.sh`
prueba el script en el CI cambiando una vista a propósito.

## Relación con Paginaweb

En producción las aplica `migrate.py` de Paginaweb, que lee
`Paginaweb/migrations/noticias/`. Las versiones 0001 a 0004 de esta carpeta
son copia exacta de esas. Para aplicar 0005 a 0007 hay que copiarlas allá (o
hacer que `migrate.py` lea esta carpeta, `noticias/migrations/`, que es la
misma que usa el CI de este repo):

```bash
python migrate.py status --db noticias
python migrate.py up --db noticias
```

0006 crea un índice sobre todos los titulares (unos 1,3 millones): bloquea
escrituras en `noticias` mientras dura, así que conviene correrla con el
pipeline detenido.

## Comprobar

`tests/sql/esquema_esperado.sql` revisa que exista todo lo que consulta el
dashboard, con los permisos de cada rol. El CI aplica las migraciones dos
veces en una base vacía y después corre esa comprobación,
`tests/sql/probar_comparar_vistas.sh` y `tests/sql/probar_telemetria_vieja.sh`.
