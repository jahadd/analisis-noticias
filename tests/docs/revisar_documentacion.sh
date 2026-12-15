#!/usr/bin/env bash
# Revisión automática de la documentación (corre en el CI):
#   1. cada variable de entorno que lee dashboard/config/conexion.R está en la
#      tabla de dashboard/README.md;
#   2. cada ruta de archivo del repo citada entre comillas invertidas en los
#      README y en docs/ existe (relativa a la raíz o a la carpeta del .md).
# Uso, desde la raíz del repo: bash tests/docs/revisar_documentacion.sh
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/../.."

errores=0

for var in $(grep -o 'Sys.getenv("[A-Z_]*"' dashboard/config/conexion.R | sed 's/Sys.getenv("//; s/"$//' | sort -u); do
  if ! grep -q "\`$var\`" dashboard/README.md; then
    echo "dashboard/README.md no documenta la variable $var (la lee config/conexion.R)"
    errores=$((errores + 1))
  fi
done

for md in README.md dashboard/README.md migrations/README.md docs/*.md; do
  dir="$(dirname "$md")"
  while IFS= read -r ruta; do
    ruta="${ruta%/}"
    [ -e "$ruta" ] || [ -e "$dir/$ruta" ] || {
      echo "$md cita \`$ruta\`, que no existe"
      errores=$((errores + 1))
    }
  done < <(grep -o '`[A-Za-z0-9_./-]*/[A-Za-z0-9_.-]*\.\(R\|sh\|sql\|md\|yml\)`' "$md" | tr -d '`' | grep -v '^/' | sort -u)
done

if [ "$errores" -gt 0 ]; then
  echo "documentación: $errores problema(s)"
  exit 1
fi
echo "documentación: ok"
