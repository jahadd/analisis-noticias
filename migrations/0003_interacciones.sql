-- Interacciones del dashboard Shiny de noticias (búsquedas, filtros, cambios de
-- pestaña, clicks) -- hasta ahora no se registraba ninguna. Tabla minimalista a
-- propósito (tipo/valor/fecha): el dashboard R solo necesita un INSERT simple por
-- evento, sin sesión/IP/UA (eso ya lo cubre `web_analytics_eventos` para el sitio
-- Flask; acá es contenido de uso, no de tráfico).
CREATE TABLE IF NOT EXISTS noticias_interacciones (
    id         BIGSERIAL PRIMARY KEY,
    tipo       VARCHAR(40) NOT NULL,
    valor      TEXT,
    created_at TIMESTAMPTZ NOT NULL DEFAULT NOW()
);

CREATE INDEX IF NOT EXISTS idx_noticias_interacciones_tipo_fecha
    ON noticias_interacciones (tipo, created_at DESC);
CREATE INDEX IF NOT EXISTS idx_noticias_interacciones_fecha
    ON noticias_interacciones (created_at DESC);

COMMENT ON TABLE noticias_interacciones IS
    'Interacciones del dashboard Shiny: tipo (cambio_pestana, busqueda_titulo, '
    'filtro_medio_tendencias, filtro_medio_medios, filtro_medio_sentimiento, '
    'click_sentimiento, red_palabras_medio, red_palabras_fuente, '
    'red_palabras_umbral_coocurrencia, red_palabras_max_nodos, '
    'red_palabras_umbral_semantico) + valor (término/medio/pestaña/valor de slider).';
