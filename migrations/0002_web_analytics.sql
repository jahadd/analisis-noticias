-- Tabla durable de analytics web (ingesta movida de SQLite a PostgreSQL).
CREATE TABLE IF NOT EXISTS web_analytics_eventos (
    id          BIGSERIAL PRIMARY KEY,
    ts          TIMESTAMPTZ NOT NULL DEFAULT now(),
    tipo        TEXT NOT NULL,
    payload     JSONB,
    session_id  TEXT,
    ip_hash     TEXT,
    pais        TEXT,
    ciudad      TEXT,
    referrer    TEXT,
    ua_browser  TEXT,
    ua_os       TEXT,
    ua_mobile   SMALLINT
);

CREATE INDEX IF NOT EXISTS idx_web_analytics_tipo_ts ON web_analytics_eventos (tipo, ts);
CREATE INDEX IF NOT EXISTS idx_web_analytics_session ON web_analytics_eventos (session_id);
