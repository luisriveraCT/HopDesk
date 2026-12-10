#!/usr/bin/env bash
# =============================================================================
# /usr/local/bin/hopdesk-publicar (AWS0; source: infra/servidor/publicar.sh)
#
#   hopdesk-publicar <hopdesk|staging|analitica> <hash>   # publish that package
#   hopdesk-publicar <hopdesk|staging|analitica> --anterior  # back to the previous one
#   hopdesk-publicar --version
#
# 1. downloads s3://hopdesk-deploy-<account>/<paquete>/<hash>.tar.gz
#    (hopdesk and staging use the same HopDesk package; analitica its own);
# 2. writes the app's environment from SSM /hopdesk/<app>/ (never printed):
#    .Renviron (owner shiny, 600) for HopDesk; for Analítica, its env file;
# 3. guard: staging only on the dev bucket, hopdesk only on the prod one;
# 4. smoke test (HopDesk: app.R loads and gives a Shiny app; Analítica: the
#    venv has its requirements and app.py compiles), as user shiny;
# 5. only if it passed: the app's link moves to the new release and that
#    app restarts. If anything fails, the app stays exactly as it was.
# Keeps the last 5 releases per app. Prints no secret and no signed URL.
# =============================================================================
set -euo pipefail
[ "${1:-}" = "--version" ] && { echo "hopdesk-publicar AWS0"; exit 0; }
APP="${1:-}"; QUE="${2:-}"
case "$APP" in hopdesk|staging) PAQ=hopdesk ;; analitica) PAQ=analitica ;; *) echo "app: hopdesk, staging o analitica" >&2; exit 2 ;; esac
[ -n "$QUE" ] || { echo "uso: hopdesk-publicar <app> <hash>|--anterior" >&2; exit 2; }
[ "$(id -u)" = 0 ] || { echo "corre como root" >&2; exit 2; }
REGION="${AWS_REGION:-us-east-1}"
REL="/srv/releases/$APP"; ENLACE="/srv/shiny-server/$APP"
install -d -o shiny -g shiny "$REL"

cambiar() {   # cambiar <dir>: move the link atomically and restart only that app
  local nuevo="$1" previo
  previo="$(readlink -f "$ENLACE" 2>/dev/null || true)"
  ln -sfn "$nuevo" "$ENLACE.tmp" && mv -Tf "$ENLACE.tmp" "$ENLACE"
  [ -n "$previo" ] && [ "$previo" != "$nuevo" ] && echo "$previo" > "$REL/ANTERIOR"
  echo "$nuevo" > "$REL/ACTUAL"
  sudo -u shiny touch "$nuevo/restart.txt"
  echo "== $APP ahora es $(basename "$nuevo")"
}

if [ "$QUE" = "--anterior" ]; then
  [ -s "$REL/ANTERIOR" ] && [ -d "$(cat "$REL/ANTERIOR")" ] || { echo "no hay versión anterior de $APP" >&2; exit 1; }
  cambiar "$(cat "$REL/ANTERIOR")"; exit 0
fi
case "$QUE" in *[!0-9a-f]*|"") echo "el hash solo lleva 0-9 y a-f" >&2; exit 2 ;; esac

CUENTA="$(aws sts get-caller-identity --region "$REGION" --query Account --output text)"
DESTINO="$REL/$QUE"
# Republishing the live hash (e.g. to pick up changed parameters) must never
# touch the directory in use: it goes to a new name, hash + UTC time.
[ "$(readlink -f "$ENLACE" 2>/dev/null || true)" = "$DESTINO" ] && DESTINO="$DESTINO-$(date -u +%Y%m%dT%H%M%S)"
TMP="$(mktemp -d)"; trap 'rm -rf "$TMP"' EXIT
echo "== bajando $PAQ/$QUE"
aws s3 cp --region "$REGION" --only-show-errors "s3://hopdesk-deploy-$CUENTA/$PAQ/$QUE.tar.gz" "$TMP/p.tar.gz"
rm -rf "$DESTINO.nuevo"; install -d "$DESTINO.nuevo"
tar -xzf "$TMP/p.tar.gz" -C "$DESTINO.nuevo"
# PERF14: the package's hash, for app.R's "[VERSION]" line in the R log (one per
# process; tablas/scripts/vel_prod.R reads it). Never in git (.gitignore).
if [ "$PAQ" = hopdesk ]; then echo "$QUE" > "$DESTINO.nuevo/VERSION"; fi

# Environment from SSM: KEY=value, values quoted for R (" and \ escaped).
aws ssm get-parameters-by-path --region "$REGION" --path "/hopdesk/$APP" --with-decryption \
  --query 'Parameters[].[Name,Value]' --output json > "$TMP/p.json"
python3 - "$TMP/p.json" "$TMP/entorno" "$APP" <<'PYEOF'
import json, sys, re
src, out, app = sys.argv[1:]
pares = json.load(open(src))
if not pares: sys.exit(f"no hay parámetros en /hopdesk/{app}")
with open(out, "w") as f:
    for nombre, valor in pares:
        k = nombre.rsplit("/", 1)[-1]
        if not re.fullmatch(r"[A-Z][A-Z0-9_]*", k): sys.exit(f"nombre de variable raro: {k}")
        if "\n" in valor: sys.exit(f"{k}: el valor tiene un salto de línea")
        if app == "analitica" and any(c in valor for c in "$`"):
            sys.exit(f"{k}: $ o ` no van en un valor de Analítica (lo lee sh)")
        v = valor.replace("\\", "\\\\").replace('"', '\\"')
        f.write(f'{k}="{v}"\n')
PYEOF
BUCKET="$(sed -n 's/^S3_BUCKET="\(.*\)"$/\1/p' "$TMP/entorno")"
case "$APP" in
  staging) [ "$BUCKET" = "antiguedad-rds-dev" ]  || { echo "ALTO: staging solo con el bucket de dev" >&2; exit 1; } ;;
  hopdesk) [ "$BUCKET" = "antiguedad-rds-prod" ] || { echo "ALTO: hopdesk solo con el bucket de prod" >&2; exit 1; } ;;
esac
if [ "$PAQ" = hopdesk ]; then
  install -m 600 "$TMP/entorno" "$DESTINO.nuevo/.Renviron"
else
  # read by /srv/analitica/python-con-entorno through the link: it changes
  # only when the link changes, and --anterior brings its own back.
  install -m 600 "$TMP/entorno" "$DESTINO.nuevo/.entorno"
fi
chown -R shiny:shiny "$DESTINO.nuevo"

echo "== prueba de humo"
if [ "$PAQ" = hopdesk ]; then
  ( cd "$DESTINO.nuevo" && sudo -u shiny HOME=/tmp timeout 600 Rscript -e \
    'a <- source("app.R")$value; stopifnot(inherits(a, "shiny.appobj")); cat("app.R OK\n")' ) \
    > "$TMP/humo.log" 2>&1 || { tail -n 30 "$TMP/humo.log" >&2; echo "FALLÓ la prueba de humo: $APP se queda como estaba" >&2; rm -rf "$DESTINO.nuevo"; exit 1; }
else
  APPDIR="$DESTINO.nuevo/servidor"
  [ -f "$APPDIR/app.py" ] || { echo "no encuentro servidor/app.py en el paquete" >&2; rm -rf "$DESTINO.nuevo"; exit 1; }
  # servidor/app.py finds finanzas/ and dashboard/ from its own __file__
  # (RAIZ = parent of its folder). Shiny Server wants app.py at app_dir, so
  # app_dir is the release ROOT, with this entry file loading the real one by
  # its real path (abspath does not resolve symlinks).
  [ -e "$DESTINO.nuevo/app.py" ] && { echo "el paquete ya trae un app.py en la raíz: no lo piso" >&2; rm -rf "$DESTINO.nuevo"; exit 1; }
  cat > "$DESTINO.nuevo/app.py" <<'PY'
# Entrada para Shiny Server (AWS0, hopdesk-publicar): carga servidor/app.py
# por su ruta real, para que encuentre finanzas/ y dashboard/.
import importlib.util, os
_ruta = os.path.join(os.path.dirname(os.path.realpath(__file__)), "servidor", "app.py")
_spec = importlib.util.spec_from_file_location("analitica_servidor", _ruta)
_mod = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(_mod)
app = _mod.app
PY
  sudo -u shiny /srv/analitica/venv/bin/pip install -q -r "$DESTINO.nuevo/requirements.txt" > "$TMP/humo.log" 2>&1 \
    && sudo -u shiny /srv/analitica/venv/bin/python3 -m py_compile "$APPDIR/app.py" \
    || { tail -n 30 "$TMP/humo.log" >&2; echo "FALLÓ la prueba de humo: $APP se queda como estaba" >&2; rm -rf "$DESTINO.nuevo"; exit 1; }
fi

rm -rf "$DESTINO"; mv "$DESTINO.nuevo" "$DESTINO"
cambiar "$DESTINO"
# Keep the last 5 releases (never the current or the previous one).
ACT="$(cat "$REL/ACTUAL")"; ANT="$(cat "$REL/ANTERIOR" 2>/dev/null || true)"
ls -1dt "$REL"/*/ 2>/dev/null | sed 's#/$##' | tail -n +6 | while read -r d; do
  [ "$d" = "$ACT" ] || [ "$d" = "$ANT" ] || rm -rf "$d"
done
