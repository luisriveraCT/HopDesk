#!/usr/bin/env bash
# =============================================================================
# infra/servidor/desplegar.sh (AWS0): HopDesk's own server on AWS -- one EC2
# (Ubuntu 24.04, x86) that serves HopDesk, its staging copy and Analítica.
# Design: hopdesk_coord/tablas/reportes/AWS0_diseno.md.
#
#   bash infra/servidor/desplegar.sh --correos a@x,b@y                      # preview
#   bash infra/servidor/desplegar.sh --correos a@x,b@y --aplicar            # writes
#   ... --usuario-despliegue <iam user>   # also lets that user publish (deploy policy)
#   ... --vigilar-web                     # Route 53 check of https://app.hopdesk.app
#                                         # (only once the DNS points here: before
#                                         # that it would alarm on every check)
#
# Run it in AWS CloudShell (us-east-1). Without --aplicar it only reads and
# prints what it would do. With --aplicar it does it. Running it again
# creates nothing twice: it is idempotent.
#
# The alert emails NEVER live in the repo (it is public): they come only in
# --correos, typed when it is run. Secrets NEVER pass through this script:
# it only lists which SSM parameter NAMES are still missing.
#
# Creates or keeps:
#   1. bucket hopdesk-deploy-<account> (private; packages only, never data)
#   2. role + instance profile hopdesk-servidor: the three data buckets, read
#      the deploy bucket, read /hopdesk/* parameters, SSM Session Manager
#   3. security group hopdesk-servidor: 80 and 443 only (no SSH)
#   4. the instance hopdesk-servidor (t3.medium, gp3 30 GB encrypted,
#      IMDSv2 required, termination protection) and its fixed IP
#   5. SNS topic hopdesk-alertas + the emails; alarms: hardware -> recover,
#      instance -> reboot, CPU high; with --vigilar-web, the web check
#   6. S3: versioning on hopdesk-analytics-dashboard; on the three data
#      buckets one lifecycle rule (old versions: 90 days, the newest 20 kept),
#      merged with whatever rules a bucket already has
#   7. with --usuario-despliegue: policy hopdesk-despliegue on that user
# Touches nothing else.
# =============================================================================
set -euo pipefail

CORREOS=""; APLICAR=0; REGION="us-east-1"; TIPO="t3.medium"; USR_DEPLOY=""; VIGILAR_WEB=0
while [ $# -gt 0 ]; do
  case "$1" in
    --correos)            CORREOS="${2:-}"; shift 2 ;;
    --aplicar)            APLICAR=1; shift ;;
    --region)             REGION="${2:-}"; shift 2 ;;
    --tipo)               TIPO="${2:-}"; shift 2 ;;
    --usuario-despliegue) USR_DEPLOY="${2:-}"; shift 2 ;;
    --vigilar-web)        VIGILAR_WEB=1; shift ;;
    *) echo "argumento desconocido: $1" >&2; exit 2 ;;
  esac
done
if [ "$APLICAR" = 1 ] && [ -z "$CORREOS" ]; then
  echo "con --aplicar hace falta --correos a@x,b@y (los avisos de caída)" >&2; exit 2
fi

NOMBRE="hopdesk-servidor"
TOPICO="hopdesk-alertas"
BUCKETS_DATOS=(antiguedad-rds-prod antiguedad-rds-dev hopdesk-analytics-dashboard)
DOMINIO="app.hopdesk.app"
REGLA_ID="hopdesk-versiones-viejas"
AMI_PARAM="/aws/service/canonical/ubuntu/server/24.04/stable/current/amd64/hvm/ebs-gp3/ami-id"
TMP="$(mktemp -d)"; trap 'rm -rf "$TMP"' EXIT
PY="$(command -v python3 || command -v python || true)"
[ -n "$PY" ] || { echo "falta python3 (o python)" >&2; exit 2; }

aws_() { aws --region "$REGION" --output json "$@"; }
txt()  { aws --region "$REGION" --output text "$@" 2>/dev/null || true; }   # "" or "None" when absent
vacio() { [ -z "$1" ] || [ "$1" = "None" ]; }
existe() { "$@" >/dev/null 2>&1; }
hacer() {   # hacer "<what>" cmd...: runs only with --aplicar
  local que="$1"; shift
  if [ "$APLICAR" = 1 ]; then echo "  HACIENDO: $que"; "$@" >/dev/null; else echo "  HARÍA:    $que"; fi
}
reintentar() {   # IAM takes seconds to propagate a new role/profile: retry up to a minute
  local i=0; until "$@" >/dev/null 2>"$TMP/err"; do
    i=$((i + 1)); [ "$i" -ge 6 ] && { cat "$TMP/err" >&2; return 1; }
    echo "  ESPERANDO: IAM propagando; reintento $i/6 en 10 s"; sleep "${DESPLEGAR_ESPERA_S:-10}"
  done
}

echo "== Modo: $([ "$APLICAR" = 1 ] && echo APLICAR || echo 'VISTA PREVIA (no escribe nada)') · región $REGION · $TIPO"
CUENTA="$(aws --region "$REGION" --output text sts get-caller-identity --query Account)"
echo "== Cuenta $CUENTA"
DEPLOY_BUCKET="hopdesk-deploy-$CUENTA"

# ── 1. Deploy bucket (packages only; data buckets never take code) ──────────
if existe aws_ s3api head-bucket --bucket "$DEPLOY_BUCKET"; then echo "  YA EXISTE: bucket $DEPLOY_BUCKET"
else
  hacer "crear bucket $DEPLOY_BUCKET" aws_ s3api create-bucket --bucket "$DEPLOY_BUCKET"
fi
hacer "bloquear todo acceso público en $DEPLOY_BUCKET" aws_ s3api put-public-access-block --bucket "$DEPLOY_BUCKET" \
  --public-access-block-configuration BlockPublicAcls=true,IgnorePublicAcls=true,BlockPublicPolicy=true,RestrictPublicBuckets=true
cat > "$TMP/ciclo_deploy.json" <<'JSON'
{"Rules":[{"ID":"paquetes-viejos","Status":"Enabled","Filter":{},"Expiration":{"Days":180}}]}
JSON
hacer "paquetes de más de 180 días se borran solos" aws_ s3api put-bucket-lifecycle-configuration \
  --bucket "$DEPLOY_BUCKET" --lifecycle-configuration "file://$TMP/ciclo_deploy.json"

# ── 2. Role and instance profile ────────────────────────────────────────────
cat > "$TMP/confia_ec2.json" <<'JSON'
{"Version":"2012-10-17","Statement":[{"Effect":"Allow","Principal":{"Service":"ec2.amazonaws.com"},"Action":"sts:AssumeRole"}]}
JSON
"$PY" - "$CUENTA" "$REGION" "$DEPLOY_BUCKET" "${BUCKETS_DATOS[@]}" > "$TMP/permisos_ec2.json" <<'PYEOF'
import json, sys
cuenta, region, deploy, *datos = sys.argv[1:]
st = [
  {"Effect": "Allow", "Action": ["s3:ListBucket", "s3:GetBucketLocation", "s3:ListBucketVersions"],
   "Resource": [f"arn:aws:s3:::{b}" for b in datos]},
  {"Effect": "Allow", "Action": ["s3:GetObject", "s3:PutObject", "s3:DeleteObject", "s3:GetObjectVersion"],
   "Resource": [f"arn:aws:s3:::{b}/*" for b in datos]},
  {"Effect": "Allow", "Action": ["s3:ListBucket"], "Resource": f"arn:aws:s3:::{deploy}"},
  {"Effect": "Allow", "Action": ["s3:GetObject"], "Resource": f"arn:aws:s3:::{deploy}/*"},
  {"Effect": "Allow", "Action": ["ssm:GetParameter", "ssm:GetParameters", "ssm:GetParametersByPath"],
   "Resource": f"arn:aws:ssm:{region}:{cuenta}:parameter/hopdesk/*"},
  {"Effect": "Allow", "Action": "kms:Decrypt", "Resource": "*",
   "Condition": {"StringEquals": {"kms:ViaService": f"ssm.{region}.amazonaws.com"}}},
]
print(json.dumps({"Version": "2012-10-17", "Statement": st}))
PYEOF
if existe aws_ iam get-role --role-name "$NOMBRE"; then echo "  YA EXISTE: rol $NOMBRE"
else hacer "crear rol $NOMBRE" aws_ iam create-role --role-name "$NOMBRE" --assume-role-policy-document "file://$TMP/confia_ec2.json"; fi
hacer "poner la política del rol $NOMBRE (3 buckets de datos, leer despliegue, leer /hopdesk/*)" \
  aws_ iam put-role-policy --role-name "$NOMBRE" --policy-name servidor --policy-document "file://$TMP/permisos_ec2.json"
hacer "adjuntar AmazonSSMManagedInstanceCore (entrar sin SSH)" \
  aws_ iam attach-role-policy --role-name "$NOMBRE" --policy-arn arn:aws:iam::aws:policy/AmazonSSMManagedInstanceCore
if existe aws_ iam get-instance-profile --instance-profile-name "$NOMBRE"; then echo "  YA EXISTE: perfil de instancia $NOMBRE"
else
  hacer "crear perfil de instancia $NOMBRE" aws_ iam create-instance-profile --instance-profile-name "$NOMBRE"
  hacer "poner el rol en el perfil" aws_ iam add-role-to-instance-profile --instance-profile-name "$NOMBRE" --role-name "$NOMBRE"
fi

# ── 3. Security group: 80 and 443 only ─────────────────────────────────────
VPC="$(txt ec2 describe-vpcs --filters Name=is-default,Values=true --query 'Vpcs[0].VpcId')"
vacio "$VPC" && { echo "FALTA: no hay VPC por omisión en $REGION" >&2; exit 1; }
SG="$(txt ec2 describe-security-groups --filters Name=group-name,Values="$NOMBRE" Name=vpc-id,Values="$VPC" --query 'SecurityGroups[0].GroupId')"
if ! vacio "$SG"; then echo "  YA EXISTE: grupo de seguridad $SG"
else
  if [ "$APLICAR" = 1 ]; then
    SG="$(txt ec2 create-security-group --group-name "$NOMBRE" --description "HopDesk: solo 80 y 443" --vpc-id "$VPC" --query GroupId)"
    echo "  HACIENDO: crear grupo de seguridad $NOMBRE ($SG)"
  else echo "  HARÍA:    crear grupo de seguridad $NOMBRE"; SG="sg-NUEVO"; fi
fi
for p in 80 443; do
  if [ "$APLICAR" = 1 ]; then
    aws_ ec2 authorize-security-group-ingress --group-id "$SG" --ip-permissions \
      "IpProtocol=tcp,FromPort=$p,ToPort=$p,IpRanges=[{CidrIp=0.0.0.0/0}],Ipv6Ranges=[{CidrIpv6=::/0}]" >/dev/null 2>&1 \
      && echo "  HACIENDO: abrir $p" || echo "  YA ESTÁ: $p abierto"
  else echo "  HARÍA:    abrir $p (si no está)"; fi
done

# ── 4. Instance and fixed IP ────────────────────────────────────────────────
INST="$(txt ec2 describe-instances --filters Name=tag:Name,Values="$NOMBRE" \
  Name=instance-state-name,Values=pending,running,stopping,stopped --query 'Reservations[0].Instances[0].InstanceId')"
if ! vacio "$INST"; then echo "  YA EXISTE: instancia $INST"
else
  AMI="$(txt ssm get-parameter --name "$AMI_PARAM" --query Parameter.Value)"
  vacio "$AMI" && { echo "FALTA: no encontré la AMI de Ubuntu 24.04" >&2; exit 1; }
  if [ "$APLICAR" = 1 ]; then
    echo "  HACIENDO: crear instancia $NOMBRE ($TIPO, $AMI)"
    reintentar aws_ ec2 run-instances --image-id "$AMI" --instance-type "$TIPO" \
      --iam-instance-profile Name="$NOMBRE" --security-group-ids "$SG" \
      --metadata-options HttpTokens=required,HttpEndpoint=enabled,HttpPutResponseHopLimit=1 \
      --block-device-mappings '[{"DeviceName":"/dev/sda1","Ebs":{"VolumeSize":30,"VolumeType":"gp3","Encrypted":true,"DeleteOnTermination":true}}]' \
      --disable-api-termination \
      --tag-specifications "ResourceType=instance,Tags=[{Key=Name,Value=$NOMBRE}]" "ResourceType=volume,Tags=[{Key=Name,Value=$NOMBRE}]"
    INST="$(txt ec2 describe-instances --filters Name=tag:Name,Values="$NOMBRE" \
      Name=instance-state-name,Values=pending,running --query 'Reservations[0].Instances[0].InstanceId')"
    aws_ ec2 wait instance-running --instance-ids "$INST"
  else echo "  HARÍA:    crear instancia $NOMBRE ($TIPO, Ubuntu 24.04 $AMI, gp3 30 GB cifrado, IMDSv2, sin SSH)"; INST="i-NUEVA"; fi
fi
ALLOC="$(txt ec2 describe-addresses --filters Name=tag:Name,Values="$NOMBRE" --query 'Addresses[0].AllocationId')"
if ! vacio "$ALLOC"; then echo "  YA EXISTE: IP fija $ALLOC"
elif [ "$APLICAR" = 1 ]; then
  ALLOC="$(txt ec2 allocate-address --domain vpc --tag-specifications "ResourceType=elastic-ip,Tags=[{Key=Name,Value=$NOMBRE}]" --query AllocationId)"
  echo "  HACIENDO: reservar IP fija ($ALLOC)"
else echo "  HARÍA:    reservar IP fija"; fi
ASOC="$(txt ec2 describe-addresses --filters Name=tag:Name,Values="$NOMBRE" --query 'Addresses[0].InstanceId')"
if [ "$ASOC" = "$INST" ]; then echo "  YA ESTÁ: la IP fija apunta a $INST"
else hacer "asociar la IP fija a $INST" aws_ ec2 associate-address --allocation-id "$ALLOC" --instance-id "$INST"; fi
IP="$(txt ec2 describe-addresses --filters Name=tag:Name,Values="$NOMBRE" --query 'Addresses[0].PublicIp')"

# ── 5. Alerts ───────────────────────────────────────────────────────────────
TOPICO_ARN="arn:aws:sns:$REGION:$CUENTA:$TOPICO"
if existe aws_ sns get-topic-attributes --topic-arn "$TOPICO_ARN"; then echo "  YA EXISTE: tópico $TOPICO"
else hacer "crear tópico de avisos $TOPICO" aws_ sns create-topic --name "$TOPICO"; fi
YA_SUSCRITOS="$(txt sns list-subscriptions-by-topic --topic-arn "$TOPICO_ARN" --query 'Subscriptions[].Endpoint')"
IFS=',' read -r -a LISTA <<< "$CORREOS"
for c in "${LISTA[@]}"; do
  c="$(echo "$c" | tr -d ' ')"; [ -n "$c" ] || continue
  if printf '%s\n' $YA_SUSCRITOS | grep -qxF "$c"; then echo "  YA ESTÁ: un correo suscrito"
  else hacer "suscribir un correo (llega un mensaje para confirmar)" aws_ sns subscribe --topic-arn "$TOPICO_ARN" --protocol email --notification-endpoint "$c"; fi
done
alarma() {   # alarma <name> <metric> <namespace> <stat> <threshold> <operator> <periods> <actions...>
  local n="$1" m="$2" ns="$3" st="$4" u="$5" op="$6" per="$7"; shift 7
  hacer "alarma $n" aws_ cloudwatch put-metric-alarm --alarm-name "$n" --metric-name "$m" --namespace "$ns" \
    --statistic "$st" --period 60 --evaluation-periods "$per" --threshold "$u" --comparison-operator "$op" \
    --dimensions Name=InstanceId,Value="$INST" --alarm-actions "$@" --treat-missing-data missing
}
alarma "$NOMBRE-hardware" StatusCheckFailed_System AWS/EC2 Maximum 1 GreaterThanOrEqualToThreshold 2 \
  "arn:aws:automate:$REGION:ec2:recover" "$TOPICO_ARN"
alarma "$NOMBRE-instancia" StatusCheckFailed_Instance AWS/EC2 Maximum 1 GreaterThanOrEqualToThreshold 3 \
  "arn:aws:automate:$REGION:ec2:reboot" "$TOPICO_ARN"
hacer "alarma $NOMBRE-cpu (promedio > 80 % por 1 h)" aws_ cloudwatch put-metric-alarm --alarm-name "$NOMBRE-cpu" \
  --metric-name CPUUtilization --namespace AWS/EC2 --statistic Average --period 3600 --evaluation-periods 1 \
  --threshold 80 --comparison-operator GreaterThanThreshold --dimensions Name=InstanceId,Value="$INST" --alarm-actions "$TOPICO_ARN"
if [ "$VIGILAR_WEB" = 1 ]; then
  HC="$(aws --output text route53 list-health-checks \
    --query "HealthChecks[?HealthCheckConfig.FullyQualifiedDomainName=='$DOMINIO'].Id | [0]" 2>/dev/null || true)"
  if ! vacio "$HC"; then echo "  YA EXISTE: revisión web $HC"
  elif [ "$APLICAR" = 1 ]; then
    HC="$(aws --output text route53 create-health-check --caller-reference "hopdesk-$(date +%s)" \
      --health-check-config "Type=HTTPS,FullyQualifiedDomainName=$DOMINIO,Port=443,ResourcePath=/,RequestInterval=30,FailureThreshold=3" \
      --query HealthCheck.Id)"
    echo "  HACIENDO: revisión web de https://$DOMINIO ($HC)"
  else echo "  HARÍA:    revisión web de https://$DOMINIO cada 30 s"; HC="hc-NUEVO"; fi
  hacer "alarma $NOMBRE-web (la app no responde)" aws --region us-east-1 cloudwatch put-metric-alarm --alarm-name "$NOMBRE-web" \
    --metric-name HealthCheckStatus --namespace AWS/Route53 --statistic Minimum --period 60 --evaluation-periods 3 \
    --threshold 1 --comparison-operator LessThanThreshold --dimensions Name=HealthCheckId,Value="$HC" --alarm-actions "$TOPICO_ARN"
else echo "  (sin --vigilar-web: la revisión de https://$DOMINIO se agrega en el corte, cuando el DNS apunte aquí)"; fi

# ── 6. Backups: versioning + lifecycle for old versions ─────────────────────
for b in "${BUCKETS_DATOS[@]}"; do
  V="$(txt s3api get-bucket-versioning --bucket "$b" --query Status)"
  if [ "$V" = "Enabled" ]; then echo "  YA ESTÁ: versionado en $b"
  else hacer "activar versionado en $b" aws_ s3api put-bucket-versioning --bucket "$b" --versioning-configuration Status=Enabled; fi
  aws --region "$REGION" --output json s3api get-bucket-lifecycle-configuration --bucket "$b" > "$TMP/ciclo_actual.json" 2>/dev/null \
    || echo '{"Rules":[]}' > "$TMP/ciclo_actual.json"
  CAMBIA="$("$PY" - "$TMP/ciclo_actual.json" "$TMP/ciclo_$b.json" "$REGLA_ID" <<'PYEOF'
import json, sys
actual, salida, rid = sys.argv[1:]
reglas = json.load(open(actual)).get("Rules", [])
# S3 refuses a mix of the old root "Prefix" format and "Filter" rules: an old
# rule is rewritten to the same thing as Filter.Prefix (equivalent).
for r in reglas:
    if "Prefix" in r and "Filter" not in r:
        r["Filter"] = {"Prefix": r.pop("Prefix")}
        r["_convertida"] = True
for r in reglas:
    fmt = "Prefix viejo -> Filter" if r.pop("_convertida", False) else "Filter"
    print(f"    regla actual: {r.get('ID', '(sin ID)')} | {fmt}", file=sys.stderr)
nueva = {"ID": rid, "Status": "Enabled", "Filter": {},
         "NoncurrentVersionExpiration": {"NoncurrentDays": 90, "NewerNoncurrentVersions": 20}}
otras = [r for r in reglas if r.get("ID") != rid]
vieja = [r for r in reglas if r.get("ID") == rid]
json.dump({"Rules": otras + [nueva]}, open(salida, "w"))
print("no" if vieja and vieja[0] == nueva else "si")
PYEOF
)"
  if [ "$CAMBIA" = "no" ]; then echo "  YA ESTÁ: regla de versiones viejas en $b"
  else hacer "regla de versiones viejas en $b (90 días, quedan siempre las 20 más nuevas; las demás reglas se conservan)" \
    aws_ s3api put-bucket-lifecycle-configuration --bucket "$b" --lifecycle-configuration "file://$TMP/ciclo_$b.json"; fi
done

# ── 7. Deploy permission (optional): publish packages and run the deploy command ─
if [ -n "$USR_DEPLOY" ]; then
  "$PY" - "$CUENTA" "$REGION" "$DEPLOY_BUCKET" "$NOMBRE" > "$TMP/permisos_deploy.json" <<'PYEOF'
import json, sys
cuenta, region, deploy, nombre = sys.argv[1:]
st = [
  {"Effect": "Allow", "Action": ["s3:PutObject", "s3:GetObject"], "Resource": f"arn:aws:s3:::{deploy}/*"},
  {"Effect": "Allow", "Action": ["s3:ListBucket"], "Resource": f"arn:aws:s3:::{deploy}"},
  {"Effect": "Allow", "Action": "ssm:SendCommand",
   "Resource": f"arn:aws:ec2:{region}:{cuenta}:instance/*",
   "Condition": {"StringEquals": {"ssm:resourceTag/Name": nombre}}},
  {"Effect": "Allow", "Action": "ssm:SendCommand",
   "Resource": f"arn:aws:ssm:{region}::document/AWS-RunShellScript"},
  {"Effect": "Allow", "Action": ["ssm:GetCommandInvocation", "ssm:ListCommandInvocations", "ssm:ListCommands",
                                 "ec2:DescribeInstances"], "Resource": "*"},
]
print(json.dumps({"Version": "2012-10-17", "Statement": st}))
PYEOF
  hacer "política hopdesk-despliegue para el usuario $USR_DEPLOY (subir paquetes y mandar el comando de publicar)" \
    aws_ iam put-user-policy --user-name "$USR_DEPLOY" --policy-name hopdesk-despliegue --policy-document "file://$TMP/permisos_deploy.json"
fi

# ── 8. Which secret NAMES are still missing (values never read) ─────────────
for app in prod staging analitica; do
  N="$(txt ssm get-parameters-by-path --path "/hopdesk/$app" --query 'length(Parameters)')"
  echo "  Parámetros en /hopdesk/$app: ${N:-0} (los valores los escribe Luis en CloudShell; ver AWS0_diseno.md §4)"
done

echo "== Listo ($([ "$APLICAR" = 1 ] && echo aplicado || echo 'vista previa: nada se escribió'))."
if ! vacio "$IP"; then
  echo "   DNS en Porkbun (registros A): app, staging y analitica .hopdesk.app -> $IP"
fi
echo "   Entrar a la máquina, sin SSH: aws ssm start-session --target <id de la instancia>"
