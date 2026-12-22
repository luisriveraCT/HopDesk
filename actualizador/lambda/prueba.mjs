// Pruebas de la puerta de entrada. Sin AWS: S3 en memoria.
// Correr: node actualizador/lambda/prueba.mjs
import crypto from "node:crypto";
import { crearPuerta, firmarPeticion, prefirmar, huellaHash } from "./index.mjs";

let pasan = 0, fallan = 0;
const ok = (cond, nombre) => {
  if (cond) { pasan++; console.log("PASS " + nombre); }
  else { fallan++; console.log("FAIL: " + nombre); }
};

// ── 1. SigV4 contra los ejemplos publicados de S3 ───────────────────────────
const credEj = { accessKeyId: "AKIAIOSFODNN7EXAMPLE",
                 secretAccessKey: "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY" };
const fechaEj = new Date("2013-05-24T00:00:00Z");
{
  const h = firmarPeticion({ metodo: "GET", host: "examplebucket.s3.amazonaws.com",
    ruta: "/test.txt", encabezados: { range: "bytes=0-9" }, cred: credEj,
    region: "us-east-1", ahora: fechaEj });
  ok(h.authorization.endsWith("Signature=f0e8bdb87c964420e857bd35b5d6ed310bd44f0170aba48dd91039c6036bdb41"),
     "1a SigV4 GET con encabezados = ejemplo publicado");
}
{
  const h = firmarPeticion({ metodo: "PUT", host: "examplebucket.s3.amazonaws.com",
    ruta: "/test%24file.text",
    encabezados: { date: "Fri, 24 May 2013 00:00:00 GMT", "x-amz-storage-class": "REDUCED_REDUNDANCY" },
    cuerpo: "Welcome to Amazon S3.", cred: credEj, region: "us-east-1", ahora: fechaEj });
  ok(h.authorization.endsWith("Signature=98ad721746da40c64f1a55b78f14c238d841ea1380cd77a1b5971af0ece108bd"),
     "1b SigV4 PUT con cuerpo = ejemplo publicado");
}
{
  const u = prefirmar({ metodo: "GET", host: "examplebucket.s3.amazonaws.com", ruta: "/test.txt",
    cred: credEj, region: "us-east-1", ahora: fechaEj, vigenciaSeg: 86400 });
  ok(u.endsWith("X-Amz-Signature=aeeed9bbccd4d02ee5c0109b86d86835f995330da4c265957d157751f604d404"),
     "1c URL prefirmada = ejemplo publicado");
}

// ── 2. Puerta con S3 en memoria ──────────────────────────────────────────────
function almacenMemoria() {
  const m = new Map();
  return {
    m,
    async get(k) { return m.has(k) ? m.get(k) : null; },
    async put(k, t, { soloSiNoExiste = false } = {}) {
      if (soloSiNoExiste && m.has(k)) return "existe";
      m.set(k, t); return "ok";
    },
    prefirmarPut(k, v) { return `https://prefirmada/${k}?v=${v}`; },
  };
}

let ahora = new Date("2026-12-22T18:00:00Z");
const al = almacenMemoria();
const logs = [];
const puerta = crearPuerta({ almacen: al, reloj: () => ahora, log: (o) => logs.push(o) });
const llamar = async (ruta, cuerpo, extra = {}) => {
  const r = await puerta({ rawPath: ruta, requestContext: { http: { method: "POST" } },
                           body: JSON.stringify(cuerpo), ...extra });
  return { status: r.statusCode, b: JSON.parse(r.body) };
};

const { publicKey, privateKey } = crypto.generateKeyPairSync("rsa", { modulusLength: 2048 });
const jwk = publicKey.export({ format: "jwk" });
const pub = { n: jwk.n, e: jwk.e };
const firmar = (texto, llave = privateKey) =>
  crypto.sign("sha256", Buffer.from(texto, "utf8"), llave).toString("base64");
const sha = (s) => crypto.createHash("sha256").update(s, "utf8").digest("hex");
const iso = (d) => d.toISOString().replace(/\.\d{3}Z$/, "Z");

const huella = { machine_guid: "ABC-123", uuid: "UUID-9", sid: "S-1-5-21-1",
                 nombre_equipo: "LAPTOP-ANA", usuario_windows: "ana", mac: "00-11-22",
                 windows: "Microsoft Windows NT 10.0.26300.0" };
const CLI = "networks", USR = "ana.perez", COD = "c0d1g0-de-activacion-unico-123456";

ok(huellaHash(huella) === sha("abc-123|uuid-9|s-1-5-21-1"), "2a huella_hash = sha256(núcleo en minúsculas)");
ok(huellaHash({ ...huella, machine_guid: " abc-123 " }) === huellaHash(huella), "2b huella_hash ignora espacios");

const cuerpoActivar = (extra = {}) => {
  const ts = iso(ahora);
  const b = { cliente: CLI, usuario: USR, codigo: COD, pub, huella, ts, version: "1.0.0", ...extra };
  b.firma = firmar(`activar|${b.cliente}|${b.usuario}|${sha(b.codigo)}|${b.ts}|${huellaHash(b.huella)}`);
  return b;
};

// Sin código registrado por la app.
let r = await llamar("/activar", cuerpoActivar());
ok(r.status === 403 && r.b.error === "codigo_invalido", "3a activar sin código registrado → codigo_invalido");

al.m.set(`${CLI}/actualizador/codigos/${sha(COD)}.json`,
  JSON.stringify({ cliente: CLI, usuario: USR, vence: "2026-12-23T18:00:00Z", emitido_por: USR }));

r = await llamar("/activar", { ...cuerpoActivar(), firma: firmar("otra cosa") });
ok(r.status === 401 && r.b.error === "firma_invalida", "3b activar con firma que no corresponde → firma_invalida");

r = await llamar("/activar", cuerpoActivar({ usuario: "otro.usuario" }));
ok(r.status === 403 && r.b.error === "codigo_invalido", "3c código de otro usuario → codigo_invalido");

r = await llamar("/activar", cuerpoActivar({ ts: "2026-12-22T17:00:00Z" }));
ok(r.status === 401 && r.b.error === "reloj", "3d hora a 60 min → reloj");

r = await llamar("/activar", cuerpoActivar());
ok(r.status === 200 && /^eq_[0-9a-f]{16}$/.test(r.b.id_equipo), "3e activación correcta devuelve id_equipo");
const ID = r.b.id_equipo;
const reg = JSON.parse(al.m.get(`${CLI}/erp_entrante/_equipos/${ID}.json`) ?? "null");
ok(reg && reg.pub.n === pub.n && reg.huella_hash === huellaHash(huella) && reg.usuario === USR,
   "3f el equipo queda registrado con su llave y su huella");

r = await llamar("/activar", cuerpoActivar());
ok(r.status === 403 && r.b.error === "codigo_usado", "3g el mismo código otra vez → codigo_usado");

{
  const COD2 = "codigo-vencido-0000000000000000";
  al.m.set(`${CLI}/actualizador/codigos/${sha(COD2)}.json`,
    JSON.stringify({ cliente: CLI, usuario: USR, vence: "2026-12-22T17:59:59Z" }));
  r = await llamar("/activar", cuerpoActivar({ codigo: COD2 }));
  ok(r.status === 403 && r.b.error === "codigo_vencido", "3h código vencido → codigo_vencido");
}

// ── corrida ──
const cuerpoCorrida = (extra = {}, llave = privateKey) => {
  const b = { cliente: CLI, id_equipo: ID, ts: iso(ahora), nonce: crypto.randomBytes(8).toString("hex"),
              huella, version: "1.0.0", ...extra };
  b.firma = firmar(`corrida|${b.cliente}|${b.id_equipo}|${b.ts}|${b.nonce}|${huellaHash(b.huella)}`, llave);
  return b;
};

r = await llamar("/corrida", cuerpoCorrida());
ok(r.status === 503 && r.b.error === "no_configurado", "4a sin revocados.json → no_configurado (cierra)");

al.m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [], usuarios: [] }));
r = await llamar("/corrida", cuerpoCorrida());
ok(r.status === 503 && r.b.error === "no_configurado", "4b sin plan.json → no_configurado");

const plan = { cada_min: 30, objetivos: [{ id_conexion: "c_1", erp_type: "sap_b1_service_layer",
  empresa: "NG", config: { url: "https://10.0.0.5:50000/b1s/v1", company: "NG_PROD", ssl_verify: false },
  extraccion: { familia: "http_odata" } }] };
al.m.set(`${CLI}/actualizador/plan.json`, JSON.stringify(plan));
r = await llamar("/corrida", cuerpoCorrida());
ok(r.status === 200 && r.b.plan.objetivos.length === 1 && r.b.cada_min === 30, "4c corrida correcta devuelve el plan");
ok(r.b.urls?.datos?.includes(`${CLI}/erp_entrante/${ID}/${r.b.corrida}_datos.json`) &&
   r.b.urls?.reporte?.includes(`${CLI}/erp_entrante/${ID}/${r.b.corrida}_reporte.json`),
   "4d las URLs prefirmadas apuntan solo a la carpeta del equipo");
ok(!JSON.stringify(r.b).match(/password|secrets|user"/i), "4e la respuesta no lleva secretos");

{
  const otra = crypto.generateKeyPairSync("rsa", { modulusLength: 2048 }).privateKey;
  r = await llamar("/corrida", cuerpoCorrida({}, otra));
  ok(r.status === 401 && r.b.error === "firma_invalida", "4f llave copiada de otro lado (otra llave) → firma_invalida");
}

r = await llamar("/corrida", cuerpoCorrida({ id_equipo: "eq_ffffffffffffffff" }));
ok(r.status === 403 && r.b.error === "equipo_desconocido", "4g equipo no registrado → equipo_desconocido");

r = await llamar("/corrida", cuerpoCorrida({ cliente: "otrocliente" }));
ok(r.status === 403 && r.b.error === "equipo_desconocido", "4h el mismo equipo pidiendo otro cliente → equipo_desconocido");

r = await llamar("/corrida", cuerpoCorrida({ huella: { ...huella, machine_guid: "OTRA-MAQUINA" } }));
ok(r.status === 403 && r.b.error === "huella_cambiada", "4i huella de núcleo distinta → huella_cambiada");
ok([...al.m.keys()].some((k) => k.startsWith(`${CLI}/erp_entrante/_negados/`)), "4j la negación queda en _negados/");

r = await llamar("/corrida", cuerpoCorrida({ huella: { ...huella, mac: "AA-BB", nombre_equipo: "OTRO" } }));
ok(r.status === 200, "4k cambiar MAC o nombre del equipo no niega");

al.m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [ID], usuarios: [] }));
r = await llamar("/corrida", cuerpoCorrida());
ok(r.status === 403 && r.b.error === "revocado", "4l equipo revocado → revocado");

al.m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [], usuarios: [USR] }));
r = await llamar("/corrida", cuerpoCorrida());
ok(r.status === 403 && r.b.error === "revocado", "4m usuario dado de baja → revocado");
al.m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [], usuarios: [] }));

for (const [nombre, cuerpo] of [
  ["cliente con ../", cuerpoCorrida({ cliente: "../networks" })],
  ["id_equipo raro", cuerpoCorrida({ id_equipo: "eq_../../x" })],
  ["nonce vacío", cuerpoCorrida({ nonce: "" })],
  ["huella sin sid", cuerpoCorrida({ huella: { ...huella, sid: " " } })],
]) {
  r = await llamar("/corrida", cuerpo);
  ok(r.status === 400 && r.b.error === "solicitud_invalida", "5 entrada inválida: " + nombre);
}
r = await puerta({ rawPath: "/corrida", requestContext: { http: { method: "GET" } } });
ok(r.statusCode === 400, "5 GET → solicitud_invalida");
r = await puerta({ rawPath: "/otra", requestContext: { http: { method: "POST" } }, body: "{}" });
ok(r.statusCode === 400, "5 ruta desconocida → solicitud_invalida");
r = await puerta({ rawPath: "/corrida", requestContext: { http: { method: "POST" } },
                   body: Buffer.from(JSON.stringify(cuerpoCorrida())).toString("base64"), isBase64Encoded: true });
ok(r.statusCode === 200, "5 cuerpo en base64 (como lo manda la URL de función) se acepta");

// La puerta nunca escribe fuera de erp_entrante/.
ok([...al.m.keys()].filter((k) => !k.startsWith(`${CLI}/actualizador/`))
     .every((k) => k.startsWith(`${CLI}/erp_entrante/`)), "6 todas las escrituras quedan en erp_entrante/");

// Error de S3 → 500 sin detalles.
{
  const roto = crearPuerta({ almacen: { get: async () => { throw new Error("S3 GET 500 detalle-interno"); },
                                         put: async () => "ok", prefirmarPut: () => "" },
                             reloj: () => ahora, log: () => {} });
  const rr = await roto({ rawPath: "/corrida", requestContext: { http: { method: "POST" } },
                          body: JSON.stringify(cuerpoCorrida()) });
  ok(rr.statusCode === 500 && !rr.body.includes("detalle-interno"), "7 un error de S3 no filtra detalles");
}

console.log(`\n${pasan} pasan, ${fallan} fallan`);
process.exit(fallan ? 1 : 0);
