#!/usr/bin/env bash
# AWS0: preparar.sh + publicar.sh in a throwaway ubuntu:24.04 container (no
# AWS: a fake `aws` serves a local package and parameters). Slow (installs R
# and ~118 packages): run it in the background.
#   bash infra/servidor/test_preparar_docker.sh
# Checks: preparar.sh ends well and is idempotent (2nd run); R 4.5.2 and every
# paquetes.lock version; Chrome; Shiny Server answers on 3838/3839/3840 only
# on 127.0.0.1; Caddy's config is valid and Analítica answers 503 without
# hashes; publicar.sh publishes, refuses staging on the prod bucket, keeps the
# app as it was when the smoke test fails, and goes back with --anterior.
set -u
DIR="$(cd "$(dirname "$0")" && pwd)"
IMG="ubuntu:24.04"
docker run --rm --platform linux/amd64 -v "$DIR:/infra:ro" "$IMG" bash -c '
set -u
pass=0; fail=0
ok() { if eval "$2"; then echo " PASS: $1"; pass=$((pass+1)); else echo " FAIL: $1"; fail=$((fail+1)); fi; }
cp -r /infra /tmp/infra
apt-get update -qq >/dev/null && apt-get install -y -qq sudo >/dev/null
PREPARAR_CONTENEDOR=1 bash /tmp/infra/preparar.sh > /tmp/p1.log 2>&1; r1=$?
ok "preparar.sh termina bien" "[ $r1 = 0 ] || { tail -40 /tmp/p1.log; false; }"
PREPARAR_CONTENEDOR=1 bash /tmp/infra/preparar.sh > /tmp/p2.log 2>&1; r2=$?
ok "segunda corrida termina bien (idempotente)" "[ $r2 = 0 ]"
ok "la segunda corrida no reinstala paquetes" "! grep -q \"instalando\" /tmp/p2.log"
ok "R 4.5.2" "R --version | head -1 | grep -q \"R version 4.5.2 \""
ok "versiones exactas de paquetes.lock" "grep -q \"OK: .* paquetes en su versión exacta\" /tmp/p1.log"
ok "aws.ec2metadata instalado" "Rscript -e \"packageVersion(\\\"aws.ec2metadata\\\")\" >/dev/null 2>&1"
ok "Chrome instalado" "google-chrome --version >/dev/null"
ok "Caddy: configuración válida y Analítica en 503 sin hashes" "caddy validate --config /etc/caddy/Caddyfile --adapter caddyfile >/dev/null 2>&1 && grep -q \"respond .*503\" /etc/caddy/Caddyfile"
ok "Caddy borra el X-HD-Usuario de fuera" "grep -q \"request_header -X-HD-Usuario\" /etc/caddy/Caddyfile"
ok "hashes solo para root" "[ \"\$(stat -c %a /etc/caddy/hopdesk.env)\" = 600 ]"
/opt/shiny-server/bin/shiny-server >/tmp/ss.log 2>&1 & sleep 8
ok "Shiny Server escucha 3838/3839/3840 solo en 127.0.0.1" "ss -ltn | grep -q \"127.0.0.1:3838\" && ss -ltn | grep -q \"127.0.0.1:3840\" && ! ss -ltn | grep -qE \"0.0.0.0:38(38|39|40)\""
ok "app_idle_timeout 0 en las tres apps" "[ \"\$(grep -c \"app_idle_timeout 0\" /etc/shiny-server/shiny-server.conf)\" = 3 ]"
ok "publicador instalado" "hopdesk-publicar --version | grep -q AWS0"
ok "limpieza diaria de logs de más de 30 días" "[ -x /etc/cron.daily/hopdesk-logs ] && grep -q \"mtime +30\" /etc/cron.daily/hopdesk-logs"
ok "python de Analítica lee el .entorno de la versión viva" "grep -q \"/srv/shiny-server/analitica/.entorno\" /srv/analitica/python-con-entorno"

# publicar.sh with a fake aws and tiny packages.
mkdir -p /tmp/fake /tmp/paq/ok /tmp/paq/malo
echo "a <- shiny::shinyApp(shiny::fluidPage(\"hola\"), function(input, output) NULL)" > /tmp/paq/ok/app.R
echo "stop(\"roto a propósito\")" > /tmp/paq/malo/app.R
tar -czf /tmp/fake/aaa111.tar.gz -C /tmp/paq/ok . ; tar -czf /tmp/fake/bbb222.tar.gz -C /tmp/paq/ok . ; tar -czf /tmp/fake/ccc333.tar.gz -C /tmp/paq/malo .
cat > /usr/local/bin/aws <<"FAKE"
#!/bin/sh
case "$*" in
  *"sts get-caller-identity"*) echo 111122223333 ;;
  *"s3 cp"*) h=$(echo "$*" | sed -n "s#.*/\([0-9a-f]*\)\.tar\.gz.*#\1#p"); cp "/tmp/fake/$h.tar.gz" "$(echo "$*" | awk "{print \$NF}")" ;;
  *"get-parameters-by-path"*"/hopdesk/staging"*) echo "[[\"/hopdesk/staging/S3_BUCKET\",\"${FAKE_BUCKET:-antiguedad-rds-dev}\"],[\"/hopdesk/staging/RESEND_API_KEY\",\"sandbox\"]]" ;;
  *) exit 1 ;;
esac
FAKE
chmod +x /usr/local/bin/aws
hopdesk-publicar staging aaa111 > /tmp/pub1.log 2>&1
ok "publica staging" "[ \"\$(readlink -f /srv/shiny-server/staging)\" = /srv/releases/staging/aaa111 ]"
touch /srv/releases/staging/aaa111/marca-viva
hopdesk-publicar staging aaa111 > /tmp/pub1b.log 2>&1; r=$?
ok "republicar el hash vivo no toca su carpeta y va a un nombre nuevo" "[ $r = 0 ] && [ -e /srv/releases/staging/aaa111/marca-viva ] && readlink -f /srv/shiny-server/staging | grep -q \"/aaa111-[0-9]\""
hopdesk-publicar staging aaa111 > /tmp/pub1c.log 2>&1
ok "y otra vez de vuelta a aaa111" "[ \"\$(readlink -f /srv/shiny-server/staging)\" = /srv/releases/staging/aaa111 ]"
ok "el .Renviron es solo de shiny" "[ \"\$(stat -c %a:%U /srv/releases/staging/aaa111/.Renviron)\" = 600:shiny ] && grep -q \"^S3_BUCKET=\\\"antiguedad-rds-dev\\\"\" /srv/releases/staging/aaa111/.Renviron"
FAKE_BUCKET=antiguedad-rds-prod hopdesk-publicar staging bbb222 > /tmp/pub2.log 2>&1; r=$?
ok "staging con el bucket de prod se rechaza y no cambia nada" "[ $r != 0 ] && grep -q ALTO /tmp/pub2.log && [ \"\$(readlink -f /srv/shiny-server/staging)\" = /srv/releases/staging/aaa111 ]"
hopdesk-publicar staging ccc333 > /tmp/pub3.log 2>&1; r=$?
ok "una prueba de humo que falla deja la app como estaba" "[ $r != 0 ] && grep -q \"FALLÓ la prueba de humo\" /tmp/pub3.log && [ \"\$(readlink -f /srv/shiny-server/staging)\" = /srv/releases/staging/aaa111 ]"
hopdesk-publicar staging bbb222 > /tmp/pub4.log 2>&1
ok "publica la siguiente" "[ \"\$(readlink -f /srv/shiny-server/staging)\" = /srv/releases/staging/bbb222 ]"
hopdesk-publicar staging --anterior > /tmp/pub5.log 2>&1
ok "--anterior vuelve a la previa" "[ \"\$(readlink -f /srv/shiny-server/staging)\" = /srv/releases/staging/aaa111 ]"
ok "ningún secreto en lo que imprime el publicador" "! grep -q sandbox /tmp/pub1.log /tmp/pub4.log"
echo "== $pass pass, $fail fail"
[ "$fail" = 0 ]
'
