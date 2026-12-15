#!/usr/bin/env bash
# Prueba de scripts/comparar_vistas_materializadas.sh contra un PostgreSQL de
# prueba (usa PGHOST/PGPORT/PGUSER/PGPASSWORD; el usuario debe poder crear
# bases). Crea su propia base `prueba_vistas_<pid>` y la borra al terminar.
#
#   1. Base recién migrada: las vistas coinciden (código 0).
#   2. Una vista cambiada a propósito: DIFIERE (código 1).
#   3. Una vista que no existe: la migración la creará (código 0).
#
# Uso, desde la raíz del repo: bash tests/sql/probar_comparar_vistas.sh
set -euo pipefail

raiz="$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)"
script="$raiz/scripts/comparar_vistas_materializadas.sh"
base="prueba_vistas_$$"
mantenimiento="${BASE_MANTENIMIENTO:-postgres}"
salida="$(mktemp)"

limpiar() {
  rm -f "$salida"
  psql -X -q -d "$mantenimiento" -c "DROP DATABASE IF EXISTS \"$base\"" >/dev/null
}
trap limpiar EXIT

fallar() { echo "FALLA: $*"; cat "$salida"; exit 1; }

psql -X -q -v ON_ERROR_STOP=1 -d "$mantenimiento" -c "CREATE DATABASE \"$base\"" >/dev/null
for f in "$raiz"/migrations/0*.sql; do
  psql -X -q -v ON_ERROR_STOP=1 -d "$base" -f "$f" >/dev/null 2>&1
done

# 1. Recién migrada.
codigo=0
bash "$script" "$base" >"$salida" 2>&1 || codigo=$?
[ "$codigo" -eq 0 ] || fallar "base recién migrada: código $codigo (se esperaba 0)"
grep -q "mv_terminos_mensuales: COINCIDE" "$salida" || fallar "falta 'mv_terminos_mensuales: COINCIDE'"
grep -q "mv_terminos_por_medio_mensuales: COINCIDE" "$salida" || fallar "falta 'mv_terminos_por_medio_mensuales: COINCIDE'"
grep -q "^RESULTADO: COINCIDEN" "$salida" || fallar "falta 'RESULTADO: COINCIDEN'"
echo "ok 1: base recién migrada, las vistas coinciden"

# 2. Una vista distinta (cuenta filas en vez de sumar la frecuencia).
psql -X -q -v ON_ERROR_STOP=1 -d "$base" >/dev/null <<'SQL'
DROP MATERIALIZED VIEW mv_terminos_mensuales;
CREATE MATERIALIZED VIEW mv_terminos_mensuales AS
  SELECT termino, date_trunc('month', fecha)::date AS fecha, COUNT(*)::integer AS frecuencia
  FROM titulos_terminos_diarios
  GROUP BY termino, date_trunc('month', fecha)::date;
SQL
codigo=0
bash "$script" "$base" >"$salida" 2>&1 || codigo=$?
[ "$codigo" -eq 1 ] || fallar "vista cambiada: código $codigo (se esperaba 1)"
grep -q "mv_terminos_mensuales: DIFIERE" "$salida" || fallar "falta 'mv_terminos_mensuales: DIFIERE'"
grep -q "mv_terminos_por_medio_mensuales: COINCIDE" "$salida" || fallar "la otra vista debería coincidir"
grep -q "count(\*)" "$salida" || fallar "el diff no muestra la diferencia"
grep -q "^RESULTADO: NO COINCIDEN" "$salida" || fallar "falta 'RESULTADO: NO COINCIDEN'"
echo "ok 2: vista cambiada a propósito, el script dice DIFIERE"

# 3. Una vista que no existe en el servidor.
psql -X -q -v ON_ERROR_STOP=1 -d "$base" -c "DROP MATERIALIZED VIEW mv_terminos_mensuales" >/dev/null
codigo=0
bash "$script" "$base" >"$salida" 2>&1 || codigo=$?
[ "$codigo" -eq 0 ] || fallar "vista ausente: código $codigo (se esperaba 0)"
grep -q "mv_terminos_mensuales: NO EXISTE" "$salida" || fallar "falta 'mv_terminos_mensuales: NO EXISTE'"
echo "ok 3: vista ausente, el script dice que la migración la creará"

echo "comparar_vistas_materializadas: 3 pruebas ok"
