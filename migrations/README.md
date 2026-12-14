# Migraciones de la base `noticias_chile`

Archivos `NNNN_descripcion.sql`, en orden. Cada uno es idempotente y ninguno
borra datos.

| Versión | Qué hace |
|---|---|
| 0001 | Esquema base (el mismo contenido de `schema.sql`). |
| 0002 | `web_analytics_eventos` (visitas del sitio Flask). |
| 0003 | `noticias_interacciones` (telemetría del dashboard). |
| 0004 | Vistas `terminos_unificados_*` y roles `noticias_lectura` / `noticias_telemetria`. |
| 0005 | Lo que el pipeline creaba a mano: `analisis_cobertura`, `sentimiento_errores`, columnas `confianza` y `prompt_version`, vistas materializadas `mv_terminos_mensuales` y `mv_terminos_por_medio_mensuales`. |
| 0006 | Extensión `pg_trgm` e índice GIN de trigramas en `noticias.titulo`. |
| 0007 | Tope de 1000 caracteres en `noticias_interacciones.valor` (`NOT VALID`: no toca filas viejas). |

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
veces en una base vacía y después corre esa comprobación.
