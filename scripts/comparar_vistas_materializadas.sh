#!/usr/bin/env bash
# Compara las vistas materializadas de una base (la del servidor) con las que
# dejan las migraciones de migrations/, antes de aplicar migraciones.
#
# La migración 0005 crea mv_terminos_mensuales y mv_terminos_por_medio_mensuales
# solo si no existen; su definición en producción se hizo a mano y no estaba en
# el repo. Este script dice si la del servidor es la misma que la del repo.
#
# Cómo compara: crea en el MISMO servidor una base temporal
# (vistas_ref_<pid>), le aplica todas las migraciones y compara, vista por
# vista, pg_get_viewdef() de las dos bases. Al mismo servidor para que la
# versión de PostgreSQL que normaliza el texto sea la misma. La base temporal
# se borra al terminar. No escribe nada en la base revisada.
#
# Uso, desde la raíz del repo:
#   scripts/comparar_vistas_materializadas.sh [base]     # por defecto $PGDATABASE
#
# Variables:
#   PGHOST, PGPORT, PGUSER, PGPASSWORD  conexión (el usuario debe poder crear bases)
#   PSQL                comando psql (por defecto "psql"); con Docker, por ejemplo:
#                       PSQL="docker compose exec -T postgres psql -U postgres"
#   BASE_REFERENCIA     base ya migrada que se usa en vez de crear una temporal
#   BASE_MANTENIMIENTO  base desde la que se crea y borra la temporal (postgres)
#
# Salida: una línea por vista (COINCIDE, DIFIERE con el diff, NO EXISTE) y al
# final "RESULTADO: ...".
# Código de salida: 0 todas coinciden (o faltan y la migración las creará),
#                   1 alguna difiere, 2 error.
set -Eeuo pipefail
trap 'echo "ERROR: falló el comando de la línea $LINENO" >&2; exit 2' ERR

raiz="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
read -r -a psql_cmd <<<"${PSQL:-psql}"
base="${1:-${PGDATABASE:-}}"
mantenimiento="${BASE_MANTENIMIENTO:-postgres}"
referencia="${BASE_REFERENCIA:-}"
temporal=""
dir_tmp="$(mktemp -d)"

if [ -z "$base" ]; then
  echo "ERROR: indica la base a revisar (argumento o PGDATABASE)" >&2
  exit 2
fi

sql() { # sql <base> <consulta>: una columna, sin encabezados
  "${psql_cmd[@]}" -X -q -A -t -v ON_ERROR_STOP=1 -d "$1" -c "$2"
}

limpiar() {
  rm -rf "$dir_tmp"
  if [ -n "$temporal" ]; then
    sql "$mantenimiento" "DROP DATABASE IF EXISTS \"$temporal\"" >/dev/null || true
  fi
}
trap limpiar EXIT

vistas() { # nombres de las vistas materializadas del esquema public
  sql "$1" "SELECT matviewname FROM pg_matviews WHERE schemaname = 'public' ORDER BY 1"
}

definicion() { # definicion <base> <vista>: vacío si no existe
  sql "$1" "SELECT pg_get_viewdef(c.oid, true)
              FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace
             WHERE n.nspname = 'public' AND c.relkind = 'm' AND c.relname = '$2'"
}

if [ -z "$referencia" ]; then
  temporal="vistas_ref_$$"
  referencia="$temporal"
  echo "Creando la base temporal $temporal y aplicando migrations/ ..."
  sql "$mantenimiento" "CREATE DATABASE \"$temporal\"" >/dev/null
  for f in "$raiz"/migrations/0*.sql; do
    "${psql_cmd[@]}" -X -q -v ON_ERROR_STOP=1 -d "$temporal" <"$f" >/dev/null 2>"$dir_tmp/migracion.log" || {
      echo "ERROR: la migración $(basename "$f") falló en la base temporal:" >&2
      cat "$dir_tmp/migracion.log" >&2
      exit 2
    }
  done
fi

echo "Comparando las vistas materializadas de '$base' con las de las migraciones ('$referencia'):"
mapfile -t esperadas < <(vistas "$referencia")
if [ "${#esperadas[@]}" -eq 0 ]; then
  echo "ERROR: las migraciones no dejan ninguna vista materializada" >&2
  exit 2
fi

difieren=0
for v in "${esperadas[@]}"; do
  if ! [[ "$v" =~ ^[a-z_][a-z0-9_]*$ ]]; then
    echo "ERROR: nombre de vista inesperado: $v" >&2
    exit 2
  fi
  definicion "$referencia" "$v" >"$dir_tmp/migraciones.sql"
  definicion "$base" "$v" >"$dir_tmp/servidor.sql"
  if [ ! -s "$dir_tmp/servidor.sql" ]; then
    echo "  $v: NO EXISTE en '$base' (la migración 0005 la creará con la definición del repo)"
  elif cmp -s "$dir_tmp/migraciones.sql" "$dir_tmp/servidor.sql"; then
    echo "  $v: COINCIDE"
  else
    echo "  $v: DIFIERE (- migraciones, + servidor):"
    diff -u --label migraciones --label servidor "$dir_tmp/migraciones.sql" "$dir_tmp/servidor.sql" |
      sed 's/^/      /' || true
    difieren=$((difieren + 1))
  fi
done

# Vistas del servidor que ninguna migración crea: solo se informan.
while IFS= read -r v; do
  [ -n "$v" ] || continue
  if ! printf '%s\n' "${esperadas[@]}" | grep -qxF "$v"; then
    echo "  $v: solo en '$base' (ninguna migración la crea; no se compara)"
  fi
done < <(vistas "$base")

if [ "$difieren" -gt 0 ]; then
  echo "RESULTADO: NO COINCIDEN ($difieren vista(s) distinta(s)). No migres todavía:"
  echo "  decide cuál definición vale y, si es la del servidor, pásala a una migración nueva."
  exit 1
fi
echo "RESULTADO: COINCIDEN. Las vistas del servidor son las de las migraciones; se puede migrar."
