#!/usr/bin/env bash
# AWS0: desplegar.sh against a fake `aws` that logs every call (no AWS).
#   bash infra/servidor/test_desplegar.sh
# Checks: preview writes nothing; --aplicar without --correos is refused;
# --aplicar creates each thing once; a second --aplicar over existing
# resources creates nothing new; existing lifecycle rules are kept; no email
# address is written in the repo's script.
set -u
DIR="$(cd "$(dirname "$0")" && pwd)"
T="$(mktemp -d)"; trap 'rm -rf "$T"' EXIT
mkdir -p "$T/bin"
cat > "$T/bin/aws" <<'FAKE'
#!/usr/bin/env bash
echo "$*" >> "$FAKE_LOG"
a="$*"
e="${FAKE_EXISTE:-0}"
case "$a" in
  *"sts get-caller-identity"*) echo 111122223333 ;;
  *"describe-vpcs"*) echo vpc-1 ;;
  *"ssm get-parameter --name /aws/service"*) echo ami-1 ;;
  *"describe-security-groups"*) [ "$e" = 1 ] && echo sg-1 || echo None ;;
  *"create-security-group"*) echo sg-1 ;;
  *"describe-instances"*) if [ "$e" = 1 ] || [ -f "$FAKE_LOG.inst" ]; then echo i-1; else echo None; fi ;;
  *"run-instances"*) touch "$FAKE_LOG.inst" ;;
  *"describe-addresses"*"InstanceId"*) [ "$e" = 1 ] && echo i-1 || echo None ;;
  *"describe-addresses"*"PublicIp"*) [ "$e" = 1 ] && echo 3.3.3.3 || echo None ;;
  *"describe-addresses"*) [ "$e" = 1 ] && echo eipalloc-1 || echo None ;;
  *"allocate-address"*) echo eipalloc-1 ;;
  *"list-subscriptions-by-topic"*) [ "$e" = 1 ] && printf 'a@x\tb@y\n' || echo "" ;;
  *"get-bucket-versioning"*) [ "$e" = 1 ] && echo Enabled || echo None ;;
  *"get-bucket-lifecycle-configuration"*)
    if [ "$e" = 1 ]; then
      echo '{"Rules":[{"ID":"otra-regla","Status":"Enabled","Filter":{},"Expiration":{"Days":7}},{"ID":"hopdesk-versiones-viejas","Status":"Enabled","Filter":{},"NoncurrentVersionExpiration":{"NoncurrentDays":90,"NewerNoncurrentVersions":20}}]}'
    else echo '{"Rules":[{"ID":"otra-regla","Status":"Enabled","Filter":{},"Expiration":{"Days":7}},{"ID":"regla-vieja","Status":"Enabled","Prefix":"tmp/","Expiration":{"Days":3}}]}'; fi ;;
  *"get-parameters-by-path"*) echo 0 ;;
  *"put-bucket-lifecycle-configuration"*)   # keep what would be sent, to check the merge
    f="${a##*file://}"; f="${f%% *}"; cat "$f" >> "$FAKE_LOG.ciclo"; echo >> "$FAKE_LOG.ciclo" ;;
  *"authorize-security-group-ingress"*) [ "$e" = 1 ] && exit 254 || exit 0 ;;
  *"head-bucket"*|*" get-role"*|*"get-instance-profile"*|*"get-topic-attributes"*) [ "$e" = 1 ] && exit 0 || exit 254 ;;
  *) exit 0 ;;
esac
FAKE
chmod +x "$T/bin/aws"
export PATH="$T/bin:$PATH" FAKE_LOG="$T/log" DESPLEGAR_ESPERA_S=0

pass=0; fail=0
ok() { if eval "$2"; then echo " PASS: $1"; pass=$((pass+1)); else echo " FAIL: $1"; fail=$((fail+1)); fi; }
cuenta() { [ -f "$FAKE_LOG" ] || { echo 0; return; }; grep -cE "$1" "$FAKE_LOG" || true; }
escrituras() { cuenta ' (create-|put-|attach-|add-role|run-instances|allocate-|associate-|authorize-|subscribe)'; }
limpiar() { rm -f "$FAKE_LOG" "$FAKE_LOG.inst" "$FAKE_LOG.ciclo"; }

limpiar; bash "$DIR/desplegar.sh" --correos a@x,b@y > "$T/out1" 2>&1; r=$?
ok "preview termina bien" "[ $r = 0 ]"
ok "preview no escribe nada en AWS" "[ \"\$(escrituras)\" = 0 ]"
ok "preview dice lo que haría" "grep -q 'HARÍA:    crear instancia' '$T/out1'"

limpiar; bash "$DIR/desplegar.sh" --aplicar > "$T/out2" 2>&1; r=$?
ok "--aplicar sin --correos se rechaza" "[ $r = 2 ] && [ \"\$(escrituras)\" = 0 ]"

limpiar; bash "$DIR/desplegar.sh" --correos a@x,b@y --aplicar --usuario-despliegue despliegue > "$T/out3" 2>&1; r=$?
ok "--aplicar termina bien" "[ $r = 0 ]"
ok "crea una instancia" "[ \"\$(cuenta 'run-instances')\" = 1 ]"
ok "con IMDSv2 obligatorio y protección contra borrado" "grep -q 'HttpTokens=required' '$FAKE_LOG' && grep -q 'disable-api-termination' '$FAKE_LOG'"
ok "el disco va cifrado" "grep -q '\"Encrypted\":true' '$FAKE_LOG'"
ok "reserva una IP fija" "[ \"\$(cuenta 'allocate-address')\" = 1 ]"
ok "abre solo 80 y 443" "[ \"\$(cuenta 'authorize-security-group-ingress')\" = 2 ] && ! grep -q 'FromPort=22' '$FAKE_LOG'"
ok "suscribe los 2 correos" "[ \"\$(cuenta 'sns subscribe')\" = 2 ]"
ok "regla de versiones en los 3 buckets de datos" "[ \"\$(cuenta 'put-bucket-lifecycle-configuration --bucket (antiguedad-rds|hopdesk-analytics)')\" = 3 ]"
ok "política de despliegue al usuario dado" "grep -q 'put-user-policy --user-name despliegue' '$FAKE_LOG'"
ok "sin --vigilar-web no crea revisión web" "[ \"\$(cuenta 'create-health-check')\" = 0 ]"

limpiar; FAKE_EXISTE=1 bash "$DIR/desplegar.sh" --correos a@x,b@y --aplicar > "$T/out4" 2>&1; r=$?
ok "segunda corrida termina bien" "[ $r = 0 ]"
ok "segunda corrida no crea nada nuevo" "[ \"\$(cuenta '(run-instances|allocate-address|create-role|create-bucket|create-security-group|create-instance-profile|sns subscribe|put-bucket-lifecycle-configuration --bucket (antiguedad|hopdesk-analytics)|put-bucket-versioning)')\" = 0 ]"
ok "segunda corrida reconoce lo que ya existe" "grep -q 'YA EXISTE: instancia i-1' '$T/out4' && grep -q 'YA ESTÁ: regla de versiones viejas' '$T/out4'"

# Merge, run by hand: an existing rule survives next to ours.
limpiar; FAKE_EXISTE=0 bash "$DIR/desplegar.sh" --correos a@x --aplicar > /dev/null 2>&1
ok "la regla que ya tenía el bucket se conserva junto a la nueva" \
  "grep 'otra-regla' '$FAKE_LOG.ciclo' | grep -q 'NewerNoncurrentVersions\": 20'"

ok "una regla vieja con Prefix en la raíz pasa a Filter (S3 rechaza la mezcla)" \
  "grep 'regla-vieja' '$FAKE_LOG.ciclo' | grep -q '\"Filter\": {\"Prefix\": \"tmp/\"}' && ! grep 'regla-vieja' '$FAKE_LOG.ciclo' | grep -q '\"Prefix\": \"tmp/\", \"Expiration\"'"
limpiar; bash "$DIR/desplegar.sh" --correos a@x > "$T/out5" 2>&1
ok "la vista previa muestra las reglas actuales y su formato" "grep -q 'regla actual: regla-vieja | Prefix viejo -> Filter' '$T/out5'"
ok "ningún correo escrito en el guion" "! grep -qE '[A-Za-z0-9._%+-]+@[A-Za-z0-9.-]+\.[a-z]{2,}' '$DIR/desplegar.sh'"
ok "sintaxis de bash" "bash -n '$DIR/desplegar.sh'"

echo "== $pass pass, $fail fail"
[ "$fail" = 0 ]
