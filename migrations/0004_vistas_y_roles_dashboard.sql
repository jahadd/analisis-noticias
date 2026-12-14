-- Vistas unificadas del dashboard y roles propios para el dashboard Shiny.
--
-- Hasta ahora el dashboard (repo analisis-noticias, dashboard/app.R) se
-- conectaba con el usuario dueño de la base y creaba estas vistas al arrancar,
-- así que necesitaba permiso de CREATE. Desde esta migración:
--   * las vistas se crean aquí, una vez;
--   * noticias_lectura solo puede leer las tablas de noticias (no las visitas
--     del sitio ni la telemetría);
--   * noticias_telemetria solo puede insertar en noticias_interacciones.
--
-- Los roles se crean SIN login y sin contraseña: las contraseñas no van al
-- repositorio. Activarlos es un paso manual en el servidor (ver
-- migrations/README.md, sección "Roles del dashboard de noticias").
-- Requiere que migrate.py corra con un usuario que pueda crear roles (el
-- POSTGRES_USER del contenedor lo es).

CREATE OR REPLACE VIEW terminos_unificados_diarios AS
  SELECT termino, fecha, frecuencia FROM titulos_terminos_diarios
  UNION ALL
  SELECT ngrama AS termino, fecha, n AS frecuencia FROM titulos_ngramas_diarios;

CREATE OR REPLACE VIEW terminos_unificados_por_medio AS
  SELECT termino, fecha, fuente, frecuencia FROM titulos_terminos_por_medio
  UNION ALL
  SELECT ngrama AS termino, fecha, fuente, n AS frecuencia FROM titulos_ngramas_por_medio;

DO $$
BEGIN
  IF NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'noticias_lectura') THEN
    CREATE ROLE noticias_lectura NOLOGIN;
  END IF;
  IF NOT EXISTS (SELECT 1 FROM pg_roles WHERE rolname = 'noticias_telemetria') THEN
    CREATE ROLE noticias_telemetria NOLOGIN;
  END IF;
  EXECUTE format('GRANT CONNECT ON DATABASE %I TO noticias_lectura, noticias_telemetria',
                 current_database());
END
$$;

GRANT USAGE ON SCHEMA public TO noticias_lectura, noticias_telemetria;

-- Lectura: todas las tablas y vistas de noticias, presentes y futuras
-- (las que cree el mismo dueño, que es quien corre el pipeline), menos los
-- datos de visitas del sitio, la telemetría y el registro de migraciones.
GRANT SELECT ON ALL TABLES IN SCHEMA public TO noticias_lectura;
ALTER DEFAULT PRIVILEGES IN SCHEMA public GRANT SELECT ON TABLES TO noticias_lectura;
REVOKE ALL ON web_analytics_eventos FROM noticias_lectura;
REVOKE ALL ON noticias_interacciones FROM noticias_lectura;
DO $$
BEGIN
  IF to_regclass('public.schema_migrations') IS NOT NULL THEN
    REVOKE ALL ON schema_migrations FROM noticias_lectura;
  END IF;
END
$$;

-- Telemetría: solo agregar filas (el id sale de la secuencia del BIGSERIAL).
GRANT INSERT ON noticias_interacciones TO noticias_telemetria;
GRANT USAGE ON SEQUENCE noticias_interacciones_id_seq TO noticias_telemetria;
