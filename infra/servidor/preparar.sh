#!/usr/bin/env bash
# =============================================================================
# infra/servidor/preparar.sh (AWS0): everything INSIDE the server that
# desplegar.sh created. Run as root on the instance (by SSM), from a folder
# holding this script, paquetes.lock and publicar.sh:
#
#   bash preparar.sh            # installs or keeps; safe to run again
#
# Installs, pinned: R 4.5.2 (CRAN's Ubuntu repo, held), the app's R packages
# at the EXACT versions of paquetes.lock (Posit Package Manager, noble
# binaries; source only if a binary is missing) plus aws.ec2metadata (the
# instance role's credentials for aws.s3), Google Chrome (pagedown's PDFs),
# Shiny Server OSS 1.5.24 (app_idle_timeout 0, reconnect, 127.0.0.1 only),
# Caddy (HTTPS for app/staging/analitica.hopdesk.app), Python venv tools
# (Analítica), the AWS CLI and unattended-upgrades; and puts publicar.sh at
# /usr/local/bin/hopdesk-publicar.
#
# No secret is read or written here, except the two Caddy password HASHES of
# Analítica (SSM /hopdesk/caddy/*), which go to a root-only env file. Until
# they exist, analitica.hopdesk.app answers 503: never open.
#
# PREPARAR_CONTENEDOR=1 (tests only): no systemd, no snap, no SSM.
# =============================================================================
set -euo pipefail
export DEBIAN_FRONTEND=noninteractive
DIR="$(cd "$(dirname "$0")" && pwd)"
CONT="${PREPARAR_CONTENEDOR:-0}"
R_VERSION="4.5.2"
SS_VERSION="1.5.24.1047"
SS_URL="https://download3.rstudio.org/ubuntu-20.04/x86_64/shiny-server-${SS_VERSION}-amd64.deb"
PPM="https://packagemanager.posit.co/cran/__linux__/noble/latest"
SITE_LIB="/usr/local/lib/R/site-library"
REGION="${AWS_REGION:-us-east-1}"
paso() { echo; echo "== $*"; }
[ "$(id -u)" = 0 ] || { echo "corre como root" >&2; exit 2; }
[ -f "$DIR/paquetes.lock" ] && [ -f "$DIR/publicar.sh" ] || { echo "faltan paquetes.lock o publicar.sh junto a este script" >&2; exit 2; }
. /etc/os-release
[ "${VERSION_CODENAME:-}" = "noble" ] || { echo "este guion es para Ubuntu 24.04 (noble); aquí: ${VERSION_CODENAME:-?}" >&2; exit 2; }

paso "1. Sistema base y librerías"
apt-get update -q
apt-get install -y -q --no-install-recommends ca-certificates curl gnupg wget unzip tzdata \
  build-essential gfortran pandoc python3 python3-venv python3-pip unattended-upgrades \
  libcurl4-openssl-dev libssl-dev libxml2-dev libsodium-dev zlib1g-dev libgit2-dev \
  libfontconfig1-dev libharfbuzz-dev libfribidi-dev libfreetype6-dev libpng-dev libtiff-dev libjpeg-dev \
  libmagick++-dev libwebp-dev fonts-dejavu-core fonts-liberation

paso "2. R ${R_VERSION} (fijo)"
if ! R --version 2>/dev/null | head -1 | grep -q "R version ${R_VERSION} "; then
  install -d -m 0755 /etc/apt/keyrings
  curl -fsSL https://cloud.r-project.org/bin/linux/ubuntu/marutter_pubkey.asc | gpg --dearmor --yes -o /etc/apt/keyrings/cran.gpg
  echo "deb [signed-by=/etc/apt/keyrings/cran.gpg] https://cloud.r-project.org/bin/linux/ubuntu noble-cran40/" > /etc/apt/sources.list.d/cran.list
  apt-get update -q
  V="$(apt-cache madison r-base-core | awk -v v="$R_VERSION" '$3 ~ "^"v"-" {print $3; exit}')"
  [ -n "$V" ] || { echo "no encontré r-base-core ${R_VERSION} en el repositorio de CRAN" >&2; exit 1; }
  apt-get install -y -q --allow-downgrades "r-base-core=$V" "r-base-dev=$V" "r-recommended=$V"
fi
apt-mark hold r-base-core r-base-dev r-recommended >/dev/null
R --version | head -1

paso "3. Paquetes de R con las versiones de paquetes.lock"
install -d -m 0755 "$SITE_LIB"
Rscript --vanilla - "$DIR/paquetes.lock" "$PPM" "$SITE_LIB" <<'REOF'
args <- commandArgs(TRUE); lock <- args[1]; ppm <- args[2]; lib <- args[3]
.libPaths(c(lib, .libPaths()))
options(repos = c(PPM = ppm), Ncpus = max(1L, parallel::detectCores()),
        HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
          paste(getRversion(), R.version["platform"], R.version["arch"], R.version["os"])))
l <- read.table(lock, sep = "=", col.names = c("p", "x", "v"), colClasses = "character")[, c("p", "v")]
tiene <- function(p) { v <- tryCatch(as.character(packageVersion(p, lib.loc = lib)), error = function(e) NA_character_); v }
if (!requireNamespace("pak", quietly = TRUE, lib.loc = lib))
  install.packages("pak", lib = lib, repos = sprintf("https://r-lib.github.io/p/pak/stable/%s/%s/%s",
                   .Platform$pkgType, R.version$os, R.version$arch))
falta <- l[vapply(l$p, tiene, "") %in% NA | vapply(l$p, tiene, "") != l$v, ]
if (nrow(falta)) {
  message("instalando ", nrow(falta), " paquetes")
  pak::pkg_install(sprintf("%s@%s", falta$p, falta$v), lib = lib, upgrade = FALSE, ask = FALSE, dependencies = FALSE)
}
if (is.na(tiene("aws.ec2metadata"))) pak::pkg_install("aws.ec2metadata", lib = lib, ask = FALSE)
mal <- l[vapply(l$p, tiene, "") %in% NA | vapply(l$p, tiene, "") != l$v, ]
if (nrow(mal)) { print(mal); stop("versiones distintas a paquetes.lock (arriba)") }
message("OK: ", nrow(l), " paquetes en su versión exacta, más aws.ec2metadata ", tiene("aws.ec2metadata"))
REOF

paso "4. Google Chrome (PDF de pagedown)"
if ! command -v google-chrome >/dev/null; then
  wget -q -O /tmp/chrome.deb https://dl.google.com/linux/direct/google-chrome-stable_current_amd64.deb
  apt-get install -y -q /tmp/chrome.deb; rm -f /tmp/chrome.deb
fi
google-chrome --version

paso "5. Shiny Server ${SS_VERSION}"
if ! dpkg -s shiny-server 2>/dev/null | grep -q "Version: ${SS_VERSION}"; then
  wget -q -O /tmp/ss.deb "$SS_URL"
  apt-get install -y -q /tmp/ss.deb || dpkg -i /tmp/ss.deb; rm -f /tmp/ss.deb
fi
install -d -o shiny -g shiny /srv/shiny-server /srv/releases /var/log/shiny-server
for a in hopdesk staging analitica; do
  [ -e "/srv/shiny-server/$a" ] || { install -d -o shiny -g shiny "/srv/releases/$a/vacio"
    echo "# en preparación" > "/srv/releases/$a/vacio/README.md"; ln -sfn "/srv/releases/$a/vacio" "/srv/shiny-server/$a"; }
done
cat > /etc/shiny-server/shiny-server.conf <<'CONF'
# AWS0 (infra/servidor/preparar.sh). One server block per app, each on
# 127.0.0.1 only (Caddy in front). app_idle_timeout 0: the R process never
# stops for lack of visitors (shinyapps stopped it after 5 s). reconnect
# (default on): a phone back within 15 s gets the SAME session.
run_as shiny;
preserve_logs true;
server {
  listen 3838 127.0.0.1;
  location / { app_dir /srv/shiny-server/hopdesk; log_dir /var/log/shiny-server/hopdesk;
               app_idle_timeout 0; app_init_timeout 180; }
}
server {
  listen 3839 127.0.0.1;
  location / { app_dir /srv/shiny-server/staging; log_dir /var/log/shiny-server/staging;
               app_idle_timeout 0; app_init_timeout 180; }
}
server {
  listen 3840 127.0.0.1;
  location / { app_dir /srv/shiny-server/analitica; log_dir /var/log/shiny-server/analitica;
               python /srv/analitica/python-con-entorno; app_idle_timeout 0; app_init_timeout 120; }
}
CONF
install -d -o shiny -g shiny /srv/analitica
[ -x /srv/analitica/venv/bin/python3 ] || sudo -u shiny python3 -m venv /srv/analitica/venv
# Shiny Server OSS has no per-app environment: Analítica's python is this
# wrapper, which loads the .entorno of the LIVE release (through the link,
# written by hopdesk-publicar), so --anterior brings back its environment too.
# The app only serves dashboard/data and dashboard/estaticos, never the root.
cat > /srv/analitica/python-con-entorno <<'SH'
#!/bin/sh
set -a
[ -r /srv/shiny-server/analitica/.entorno ] && . /srv/shiny-server/analitica/.entorno
set +a
exec /srv/analitica/venv/bin/python3 "$@"
SH
chmod 0755 /srv/analitica/python-con-entorno

paso "6. Caddy"
if ! command -v caddy >/dev/null; then
  curl -fsSL https://dl.cloudsmith.io/public/caddy/stable/gpg.key | gpg --dearmor --yes -o /etc/apt/keyrings/caddy.gpg
  echo "deb [signed-by=/etc/apt/keyrings/caddy.gpg] https://dl.cloudsmith.io/public/caddy/stable/deb/debian any-version main" > /etc/apt/sources.list.d/caddy.list
  apt-get update -q; apt-get install -y -q caddy
fi
H_LUIS=""; H_CONTA=""
if [ "$CONT" != 1 ]; then
  H_LUIS="$(aws ssm get-parameter --region "$REGION" --with-decryption --name /hopdesk/caddy/analitica_luis --query Parameter.Value --output text 2>/dev/null || true)"
  H_CONTA="$(aws ssm get-parameter --region "$REGION" --with-decryption --name /hopdesk/caddy/analitica_contabilidad --query Parameter.Value --output text 2>/dev/null || true)"
fi
umask 077
printf 'HD_HASH_LUIS=%s\nHD_HASH_CONTA=%s\n' "$H_LUIS" "$H_CONTA" > /etc/caddy/hopdesk.env
umask 022
if [ -n "$H_LUIS" ] && [ -n "$H_CONTA" ]; then
  ANALITICA='	basic_auth {
		luis {$HD_HASH_LUIS}
		contabilidad {$HD_HASH_CONTA}
	}
	reverse_proxy 127.0.0.1:3840 {
		header_up -X-HD-Usuario
		header_up X-HD-Usuario {http.auth.user.id}
		stream_close_delay 5m
	}'
else
  ANALITICA='	respond "Analítica: falta configurar el acceso" 503'
  echo "  (sin los hashes de /hopdesk/caddy/*: analitica responde 503; vuelve a correr preparar.sh después)"
fi
cat > /etc/caddy/Caddyfile <<CADDY
# AWS0 (infra/servidor/preparar.sh). HTTPS automatic (Let's Encrypt).
(seguro) {
	header Strict-Transport-Security "max-age=31536000"
	header -Server
	encode gzip
	request_header -X-HD-Usuario
}
app.hopdesk.app {
	import seguro
	reverse_proxy 127.0.0.1:3838 {
		stream_close_delay 5m
	}
}
staging.hopdesk.app {
	import seguro
	reverse_proxy 127.0.0.1:3839 {
		stream_close_delay 5m
	}
}
analitica.hopdesk.app {
	import seguro
$ANALITICA
}
CADDY
HD_HASH_LUIS="$H_LUIS" HD_HASH_CONTA="$H_CONTA" caddy validate --config /etc/caddy/Caddyfile --adapter caddyfile

paso "7. AWS CLI, publicador y parches automáticos"
if ! command -v aws >/dev/null; then
  if [ "$CONT" = 1 ]; then echo "  (contenedor: sin AWS CLI)"
  else snap install aws-cli --classic; fi
fi
install -m 0755 "$DIR/publicar.sh" /usr/local/bin/hopdesk-publicar
echo 'APT::Periodic::Update-Package-Lists "1"; APT::Periodic::Unattended-Upgrade "1";' > /etc/apt/apt.conf.d/20auto-upgrades
# preserve_logs true leaves one file per R/python process: without this the
# 30 GB disk fills in months. Daily, delete app logs older than 30 days.
cat > /etc/cron.daily/hopdesk-logs <<'SH'
#!/bin/sh
find /var/log/shiny-server -type f -name '*.log' -mtime +30 -delete
SH
chmod 0755 /etc/cron.daily/hopdesk-logs

if [ "$CONT" != 1 ]; then
  paso "8. Servicios"
  install -d /etc/systemd/system/caddy.service.d
  printf '[Service]\nEnvironmentFile=/etc/caddy/hopdesk.env\n' > /etc/systemd/system/caddy.service.d/hopdesk.conf
  systemctl daemon-reload
  systemctl enable --now shiny-server caddy
  systemctl restart shiny-server caddy
  systemctl --no-pager --lines=0 status shiny-server caddy | grep -E "Active:" || true
fi
echo; echo "== Listo. Publicar: hopdesk-publicar staging <hash>  ·  volver: hopdesk-publicar staging --anterior"
