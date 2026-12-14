-- Tope de tamaño para la telemetría del dashboard.
--
-- El dashboard ya recorta cada valor a 200 caracteres y limita los eventos
-- por sesión (dashboard/funciones/telemetria.R). Esta restricción es la
-- segunda barrera, en la base: ningún cliente puede guardar valores más
-- largos. NOT VALID: no revisa ni toca las filas que ya existen.

DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1 FROM pg_constraint
    WHERE conname = 'ck_noticias_interacciones_valor_largo'
      AND conrelid = 'noticias_interacciones'::regclass
  ) THEN
    ALTER TABLE noticias_interacciones
      ADD CONSTRAINT ck_noticias_interacciones_valor_largo
      CHECK (valor IS NULL OR char_length(valor) <= 1000) NOT VALID;
  END IF;
END
$$;
