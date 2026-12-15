#!/usr/bin/env bash
# Decisión de Matías (diciembre 2026): la telemetría vieja de más de 1000
# caracteres se deja como está y el tope vale solo para filas nuevas.
#
# Prueba, contra un PostgreSQL de prueba (PGHOST/PGPORT/PGUSER/PGPASSWORD; el
# usuario debe poder crear bases), que las migraciones no recortan ni borran
# esas filas: crea `prueba_telemetria_<pid>`, aplica 0001-0006, guarda una
# fila de 1500 caracteres, aplica todas las migraciones dos veces y revisa que
# la fila sigue igual y que una fila nueva de 1001 caracteres se rechaza.
# Borra la base al terminar.
#
# Uso, desde la raíz del repo: bash tests/sql/probar_telemetria_vieja.sh
set -euo pipefail

raiz="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
base="prueba_telemetria_$$"
mantenimiento="${BASE_MANTENIMIENTO:-postgres}"

limpiar() { psql -X -q -d "$mantenimiento" -c "DROP DATABASE IF EXISTS \"$base\"" >/dev/null; }
trap limpiar EXIT
sql() { psql -X -q -A -t -v ON_ERROR_STOP=1 -d "$base" -c "$1"; }
fallar() { echo "FALLA: $*"; exit 1; }

psql -X -q -v ON_ERROR_STOP=1 -d "$mantenimiento" -c "CREATE DATABASE \"$base\"" >/dev/null
for f in "$raiz"/migrations/0*.sql; do
  case "$(basename "$f")" in 0007_*) break ;; esac
  psql -X -q -v ON_ERROR_STOP=1 -d "$base" -f "$f" >/dev/null 2>&1
done

sql "INSERT INTO noticias_interacciones (tipo, valor) VALUES ('prueba_vieja', repeat('v', 1500))" >/dev/null
huella_antes="$(sql "SELECT id || ':' || md5(valor) FROM noticias_interacciones WHERE tipo = 'prueba_vieja'")"

for vuelta in 1 2; do
  for f in "$raiz"/migrations/0*.sql; do
    psql -X -q -v ON_ERROR_STOP=1 -d "$base" -f "$f" >/dev/null 2>&1
  done
done

[ "$(sql "SELECT count(*) FROM noticias_interacciones WHERE tipo = 'prueba_vieja'")" = "1" ] ||
  fallar "la fila vieja ya no está"
[ "$(sql "SELECT char_length(valor) FROM noticias_interacciones WHERE tipo = 'prueba_vieja'")" = "1500" ] ||
  fallar "la fila vieja se recortó"
[ "$(sql "SELECT id || ':' || md5(valor) FROM noticias_interacciones WHERE tipo = 'prueba_vieja'")" = "$huella_antes" ] ||
  fallar "la fila vieja cambió"
[ "$(sql "SELECT convalidated FROM pg_constraint WHERE conname = 'ck_noticias_interacciones_valor_largo'")" = "f" ] ||
  fallar "la restricción debería seguir NOT VALID (sin revisar filas viejas)"
echo "ok 1: la fila vieja de 1500 caracteres sigue igual tras aplicar las migraciones dos veces"

if sql "INSERT INTO noticias_interacciones (tipo, valor) VALUES ('prueba_nueva', repeat('n', 1001))" >/dev/null 2>&1; then
  fallar "una fila nueva de 1001 caracteres debería rechazarse"
fi
sql "INSERT INTO noticias_interacciones (tipo, valor) VALUES ('prueba_nueva', repeat('n', 1000))" >/dev/null
echo "ok 2: una fila nueva de 1001 caracteres se rechaza y una de 1000 entra"

echo "telemetria_vieja: 2 pruebas ok"
