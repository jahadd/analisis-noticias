-- Comprueba que el esquema que dejan las migraciones tiene lo que el
-- dashboard consulta, con los permisos de cada rol. Se corre con
-- psql -v ON_ERROR_STOP=1 después de aplicar migrations/ (ver el CI).
-- Cada SELECT ... LIMIT 0 falla si falta la tabla o alguna columna.

\set QUIET on
\o /dev/null

SET ROLE noticias_lectura;

SELECT id, titulo, fecha, fuente, url FROM noticias LIMIT 0;
SELECT fecha, termino, frecuencia FROM titulos_terminos_diarios LIMIT 0;
SELECT fecha, fuente, termino, frecuencia FROM titulos_terminos_por_medio LIMIT 0;
SELECT fecha, termino, frecuencia FROM mv_terminos_mensuales LIMIT 0;
SELECT fecha, fuente, termino, frecuencia FROM mv_terminos_por_medio_mensuales LIMIT 0;
SELECT fecha, total_noticias FROM metricas_titulos_diarias LIMIT 0;
SELECT fecha, fuente, termino_a, termino_b, n FROM titulos_coocurrencia LIMIT 0;
SELECT id, sentimiento, modelo, confianza, prompt_version, procesado_en FROM noticias_sentimiento LIMIT 0;
SELECT termino, fecha, frecuencia FROM terminos_unificados_diarios LIMIT 0;
SELECT termino, fecha, fuente, frecuencia FROM terminos_unificados_por_medio LIMIT 0;
SELECT analisis, fecha, n_noticias FROM analisis_cobertura LIMIT 0;

-- La lectura no ve la telemetría ni las visitas del sitio.
DO $$
BEGIN
  IF has_table_privilege('noticias_lectura', 'noticias_interacciones', 'SELECT')
     OR has_table_privilege('noticias_lectura', 'web_analytics_eventos', 'SELECT') THEN
    RAISE EXCEPTION 'noticias_lectura no debería leer telemetría ni visitas';
  END IF;
END
$$;

RESET ROLE;
SET ROLE noticias_telemetria;

INSERT INTO noticias_interacciones (tipo, valor) VALUES ('ci_prueba', 'ok');

-- Valores más largos que el tope de 0007 se rechazan.
DO $$
BEGIN
  BEGIN
    INSERT INTO noticias_interacciones (tipo, valor) VALUES ('ci_prueba', repeat('x', 1001));
    RAISE EXCEPTION 'la restricción de largo de noticias_interacciones.valor no se aplicó';
  EXCEPTION WHEN check_violation THEN
    NULL;
  END;
END
$$;

RESET ROLE;

-- La búsqueda de titulares puede usar el índice de trigramas.
DO $$
BEGIN
  IF to_regclass('public.idx_noticias_titulo_trgm') IS NULL THEN
    RAISE EXCEPTION 'falta idx_noticias_titulo_trgm';
  END IF;
END
$$;

DELETE FROM noticias_interacciones WHERE tipo = 'ci_prueba';

\o
\echo 'esquema_esperado: ok'
