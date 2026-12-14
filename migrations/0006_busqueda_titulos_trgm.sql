-- Índice de trigramas para las búsquedas en titulares.
--
-- El dashboard busca en noticias.titulo con expresiones regulares sin
-- distinguir mayúsculas (titulo ~* '\ypalabra\y' en la tabla de noticias y
-- el patrón de palabras de la pestaña Sentimiento). Sin índice, cada
-- búsqueda recorre todos los titulares del rango. pg_trgm permite usar un
-- índice GIN para ~*, ~, LIKE e ILIKE.
--
-- pg_trgm es una extensión "trusted" desde PostgreSQL 13: la puede crear el
-- dueño de la base. Crear el índice bloquea escrituras en noticias mientras
-- dura (el pipeline está detenido); en producción conviene correr esta
-- migración fuera del horario del pipeline.

CREATE EXTENSION IF NOT EXISTS pg_trgm;

CREATE INDEX IF NOT EXISTS idx_noticias_titulo_trgm
    ON noticias USING gin (titulo gin_trgm_ops);
