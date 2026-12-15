-- Objetos que la app y el pipeline usan y que hasta ahora se creaban a mano
-- o desde los scripts de R, fuera de schema.sql:
--   * analisis_cobertura y sentimiento_errores (los crean los scripts de
--     analisis/ con CREATE TABLE IF NOT EXISTS);
--   * columnas confianza y prompt_version de noticias_sentimiento (las agrega
--     analisis/run_sentimiento_ellmer.R; el dashboard lee confianza);
--   * vistas materializadas mensuales que el dashboard usa para rangos de
--     más de 180 días (run_pipeline.sh las refresca).
--
-- Todo es idempotente y no borra ni reescribe datos: en una base que ya
-- tiene estos objetos no cambia nada. Las vistas materializadas solo se
-- crean si no existen (su definición en producción no estaba en el repo;
-- la de aquí reproduce el orden de columnas ya usado en producción: fecha,
-- fuente (cuando aplica), término y frecuencia sumada).

CREATE TABLE IF NOT EXISTS analisis_cobertura (
    analisis   VARCHAR(40) NOT NULL,
    fecha      DATE NOT NULL,
    n_noticias INTEGER NOT NULL,
    CONSTRAINT pk_analisis_cobertura PRIMARY KEY (analisis, fecha)
);

COMMENT ON TABLE analisis_cobertura IS
    'Noticias por fecha al momento del último análisis (ngramas, titulos, coocurrencia); detecta backfills.';

CREATE TABLE IF NOT EXISTS sentimiento_errores (
    id          TEXT PRIMARY KEY,
    intentos    INTEGER DEFAULT 1,
    ultima_vez  TIMESTAMP DEFAULT CURRENT_TIMESTAMP
);

COMMENT ON TABLE sentimiento_errores IS
    'IDs que run_sentimiento.R no pudo clasificar, para reintentarlos con --solo-fallidos.';

ALTER TABLE noticias_sentimiento ADD COLUMN IF NOT EXISTS confianza INTEGER;
ALTER TABLE noticias_sentimiento ADD COLUMN IF NOT EXISTS prompt_version VARCHAR(30);

DO $$
BEGIN
  IF to_regclass('public.mv_terminos_mensuales') IS NULL THEN
    CREATE MATERIALIZED VIEW mv_terminos_mensuales AS
      SELECT date_trunc('month', fecha)::date AS fecha,
             termino,
             SUM(frecuencia)::integer AS frecuencia
      FROM titulos_terminos_diarios
      GROUP BY date_trunc('month', fecha)::date, termino;
    CREATE INDEX idx_mv_terminos_mensuales_fecha ON mv_terminos_mensuales (fecha, termino);
    CREATE INDEX idx_mv_terminos_mensuales_termino ON mv_terminos_mensuales (termino);
    COMMENT ON MATERIALIZED VIEW mv_terminos_mensuales IS
      'titulos_terminos_diarios sumada por mes (fecha = primer día del mes); la refresca run_pipeline.sh.';
  END IF;

  IF to_regclass('public.mv_terminos_por_medio_mensuales') IS NULL THEN
    CREATE MATERIALIZED VIEW mv_terminos_por_medio_mensuales AS
      SELECT date_trunc('month', fecha)::date AS fecha,
             fuente,
             termino,
             SUM(frecuencia)::integer AS frecuencia
      FROM titulos_terminos_por_medio
      GROUP BY date_trunc('month', fecha)::date, fuente, termino;
    CREATE INDEX idx_mv_terminos_por_medio_mensuales_fecha_fuente
      ON mv_terminos_por_medio_mensuales (fecha, fuente);
    CREATE INDEX idx_mv_terminos_por_medio_mensuales_termino
      ON mv_terminos_por_medio_mensuales (termino);
    COMMENT ON MATERIALIZED VIEW mv_terminos_por_medio_mensuales IS
      'titulos_terminos_por_medio sumada por mes y medio (fecha = primer día del mes); la refresca run_pipeline.sh.';
  END IF;

  -- Las vistas creadas después de 0004 por otro dueño no heredan sus
  -- privilegios por defecto: se dan explícitamente al rol de lectura.
  IF EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'noticias_lectura') THEN
    GRANT SELECT ON mv_terminos_mensuales, mv_terminos_por_medio_mensuales,
                    analisis_cobertura TO noticias_lectura;
  END IF;
END
$$;

-- Dueño: si esta migración la corre otro usuario (p. ej. el superusuario de
-- migrate.py), los objetos que acaba de crear pasan al dueño de la tabla
-- noticias, que es quien corre el pipeline: así puede escribir en las tablas
-- y hacer REFRESH de las vistas materializadas. No toca objetos que ya
-- tenían otro dueño.
DO $$
DECLARE
  dueno name;
  objeto record;
BEGIN
  SELECT tableowner INTO dueno FROM pg_tables
   WHERE schemaname = 'public' AND tablename = 'noticias';
  IF dueno IS NULL OR dueno = current_user THEN
    RETURN;
  END IF;
  FOR objeto IN
    SELECT c.relname, c.relkind FROM pg_class c
      JOIN pg_namespace n ON n.oid = c.relnamespace
     WHERE n.nspname = 'public'
       AND c.relname IN ('analisis_cobertura', 'sentimiento_errores',
                         'mv_terminos_mensuales', 'mv_terminos_por_medio_mensuales')
       AND pg_get_userbyid(c.relowner) = current_user
  LOOP
    IF objeto.relkind = 'm' THEN
      EXECUTE format('ALTER MATERIALIZED VIEW public.%I OWNER TO %I', objeto.relname, dueno);
    ELSE
      EXECUTE format('ALTER TABLE public.%I OWNER TO %I', objeto.relname, dueno);
    END IF;
  END LOOP;
END
$$;
