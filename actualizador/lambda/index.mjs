// =============================================================================
// actualizador/lambda/index.mjs — puerta de entrada del actualizador local.
//
// Contrato: actualizador/CONTRATO.md. Especificación de AWS:
// hopdesk_coord/tablas/tareas/ACTUALIZADOR_aws.md.
//
// Sin dependencias: S3 (GET/PUT) y las URLs prefirmadas se firman con SigV4
// usando el crypto de Node. La función no tiene secretos propios: valida al
// equipo con la llave pública que registró al activarse.
//
// Lee (lo escribe la app):   <cliente>/actualizador/codigos/<hash>.json
//                            <cliente>/actualizador/revocados.json
//                            <cliente>/actualizador/plan.json
// Lee (lo escribe ella):     <cliente>/erp_entrante/_equipos/<id>.json
// Escribe:                   <cliente>/erp_entrante/_equipos/<id>.json
//                            <cliente>/erp_entrante/_codigos_usados/<hash>
//                            <cliente>/erp_entrante/_negados/<corrida>.json
// Prefirma (para el equipo): <cliente>/erp_entrante/<id>/<corrida>_{datos|reporte}.json
// =============================================================================
import crypto from "node:crypto";

const RE_CLIENTE = /^[a-z0-9][a-z0-9_-]{0,39}$/;
const RE_EQUIPO = /^eq_[0-9a-f]{16}$/;
const RE_USUARIO = /^[^\s|/\\]{1,120}$/;
const RE_NONCE = /^[0-9a-f]{16,64}$/;
const HUELLA_CAMPOS = ["machine_guid", "uuid", "sid", "nombre_equipo",
                       "usuario_windows", "mac", "windows"];

// ── utilidades ───────────────────────────────────────────────────────────────
const sha256hex = (s) => crypto.createHash("sha256").update(s, "utf8").digest("hex");
const hmac = (k, s) => crypto.createHmac("sha256", k).update(s, "utf8").digest();
const isoSeg = (d) => d.toISOString().replace(/\.\d{3}Z$/, "Z");

export function huellaHash(h) {
  const t = (x) => String(x ?? "").trim().toLowerCase();
  return sha256hex(`${t(h.machine_guid)}|${t(h.uuid)}|${t(h.sid)}`);
}

function huellaValida(h) {
  if (!h || typeof h !== "object") return false;
  for (const c of HUELLA_CAMPOS) {
    if (typeof h[c] !== "string" || h[c].length > 300) return false;
  }
  return ["machine_guid", "uuid", "sid"].every((c) => h[c].trim().length > 0);
}

function firmaValida(pub, texto, firmaB64) {
  try {
    if (!pub || typeof pub.n !== "string" || typeof pub.e !== "string") return false;
    const key = crypto.createPublicKey({ key: { kty: "RSA", n: pub.n, e: pub.e }, format: "jwk" });
    if (key.asymmetricKeyDetails?.modulusLength < 2048) return false;
    return crypto.verify("sha256", Buffer.from(texto, "utf8"), key,
                         Buffer.from(String(firmaB64), "base64"));
  } catch {
    return false;
  }
}

// ── SigV4 para S3 ────────────────────────────────────────────────────────────
// RFC 3986: encodeURIComponent deja !'()* sin codificar; S3 los quiere codificados.
const enc = (s) => encodeURIComponent(s).replace(/[!'()*]/g,
  (c) => "%" + c.charCodeAt(0).toString(16).toUpperCase());
const encKey = (k) => k.split("/").map(enc).join("/");

function llaveFirma(secret, fecha, region) {
  const kDate = hmac("AWS4" + secret, fecha);
  const kRegion = hmac(kDate, region);
  const kService = hmac(kRegion, "s3");
  return hmac(kService, "aws4_request");
}

// Devuelve los encabezados firmados para una petición a S3 (GET o PUT).
export function firmarPeticion({ metodo, host, ruta, encabezados = {}, cuerpo = "",
                                  cred, region, ahora }) {
  const amzDate = ahora.toISOString().replace(/[-:]/g, "").replace(/\.\d{3}/, "");
  const fecha = amzDate.slice(0, 8);
  const hashCuerpo = sha256hex(cuerpo);
  const h = { host, "x-amz-content-sha256": hashCuerpo, "x-amz-date": amzDate };
  if (cred.sessionToken) h["x-amz-security-token"] = cred.sessionToken;
  for (const [k, v] of Object.entries(encabezados)) h[k.toLowerCase()] = String(v).trim();
  const nombres = Object.keys(h).sort();
  const canon = [metodo, ruta, "",
                 nombres.map((k) => `${k}:${h[k]}\n`).join(""),
                 nombres.join(";"), hashCuerpo].join("\n");
  const alcance = `${fecha}/${region}/s3/aws4_request`;
  const aFirmar = ["AWS4-HMAC-SHA256", amzDate, alcance, sha256hex(canon)].join("\n");
  const firma = hmac(llaveFirma(cred.secretAccessKey, fecha, region), aFirmar).toString("hex");
  h.authorization = `AWS4-HMAC-SHA256 Credential=${cred.accessKeyId}/${alcance}, ` +
                    `SignedHeaders=${nombres.join(";")}, Signature=${firma}`;
  delete h.host;
  return h;
}

// URL prefirmada (solo firma el host; el cuerpo va UNSIGNED-PAYLOAD).
export function prefirmar({ metodo, host, ruta, cred, region, ahora, vigenciaSeg }) {
  const amzDate = ahora.toISOString().replace(/[-:]/g, "").replace(/\.\d{3}/, "");
  const fecha = amzDate.slice(0, 8);
  const alcance = `${fecha}/${region}/s3/aws4_request`;
  const q = {
    "X-Amz-Algorithm": "AWS4-HMAC-SHA256",
    "X-Amz-Credential": `${cred.accessKeyId}/${alcance}`,
    "X-Amz-Date": amzDate,
    "X-Amz-Expires": String(vigenciaSeg),
    "X-Amz-SignedHeaders": "host",
  };
  if (cred.sessionToken) q["X-Amz-Security-Token"] = cred.sessionToken;
  const consulta = Object.keys(q).sort().map((k) => `${enc(k)}=${enc(q[k])}`).join("&");
  const canon = [metodo, ruta, consulta, `host:${host}\n`, "host", "UNSIGNED-PAYLOAD"].join("\n");
  const aFirmar = ["AWS4-HMAC-SHA256", amzDate, alcance, sha256hex(canon)].join("\n");
  const firma = hmac(llaveFirma(cred.secretAccessKey, fecha, region), aFirmar).toString("hex");
  return `https://${host}${ruta}?${consulta}&X-Amz-Signature=${firma}`;
}

// Almacén real sobre S3. get → texto o null si no existe;
// put → "ok" | "existe" (cuando If-None-Match: * falla).
// `cred` puede ser un objeto o una función que lo devuelve; en Lambda se lee
// en cada llamada porque las credenciales del rol se renuevan.
export function almacenS3({ bucket, region, cred, fetchFn = fetch, reloj = () => new Date() }) {
  if (!bucket) throw new Error("falta BUCKET");
  const host = `${bucket}.s3.${region}.amazonaws.com`;
  const c = () => (typeof cred === "function" ? cred() : cred);
  return {
    async get(key) {
      const ruta = "/" + encKey(key);
      const h = firmarPeticion({ metodo: "GET", host, ruta, cred: c(), region, ahora: reloj() });
      const r = await fetchFn(`https://${host}${ruta}`, { method: "GET", headers: h });
      // Sin ListBucket, S3 responde 403 (no 404) cuando el objeto no existe.
      if (r.status === 404 || r.status === 403) return null;
      if (!r.ok) throw new Error(`S3 GET ${r.status}`);
      return await r.text();
    },
    async put(key, texto, { soloSiNoExiste = false } = {}) {
      const ruta = "/" + encKey(key);
      const extra = { "content-type": "application/json" };
      if (soloSiNoExiste) extra["if-none-match"] = "*";
      const h = firmarPeticion({ metodo: "PUT", host, ruta, encabezados: extra,
                                 cuerpo: texto, cred: c(), region, ahora: reloj() });
      const r = await fetchFn(`https://${host}${ruta}`, { method: "PUT", headers: h, body: texto });
      if (r.status === 412) return "existe";
      if (!r.ok) throw new Error(`S3 PUT ${r.status}`);
      return "ok";
    },
    prefirmarPut(key, vigenciaSeg) {
      return prefirmar({ metodo: "PUT", host, ruta: "/" + encKey(key), cred: c(), region,
                         ahora: reloj(), vigenciaSeg });
    },
  };
}

// ── lógica de la puerta ─────────────────────────────────────────────────────
const respuesta = (status, cuerpo) => ({
  statusCode: status,
  headers: { "content-type": "application/json; charset=utf-8", "cache-control": "no-store" },
  body: JSON.stringify(cuerpo),
});

export function crearPuerta({ almacen, reloj = () => new Date(),
                              azar = (n) => crypto.randomBytes(n).toString("hex"),
                              vigenciaUrlSeg = 600, toleranciaRelojSeg = 900,
                              log = (o) => console.log(JSON.stringify(o)) }) {
  const leerJson = async (key) => {
    const t = await almacen.get(key);
    if (t == null) return null;
    try { return JSON.parse(t.replace(/^﻿/, "")); } catch { return undefined; }
  };
  const error = (status, clave, extra = {}) =>
    respuesta(status, { ok: false, error: clave, hora_servidor: isoSeg(reloj()), ...extra });
  const relojOk = (ts) => {
    const t = Date.parse(ts);
    return Number.isFinite(t) && Math.abs(t - reloj().getTime()) <= toleranciaRelojSeg * 1000;
  };

  async function activar(b) {
    if (!RE_CLIENTE.test(b.cliente ?? "") || !RE_USUARIO.test(b.usuario ?? "") ||
        typeof b.codigo !== "string" || b.codigo.length < 20 || b.codigo.length > 100 ||
        !huellaValida(b.huella) || typeof b.ts !== "string")
      return error(400, "solicitud_invalida");
    if (!relojOk(b.ts)) return error(401, "reloj");
    const hc = sha256hex(b.codigo);
    const hh = huellaHash(b.huella);
    if (!firmaValida(b.pub, `activar|${b.cliente}|${b.usuario}|${hc}|${b.ts}|${hh}`, b.firma))
      return error(401, "firma_invalida");

    const pref = `${b.cliente}/`;
    const cod = await leerJson(`${pref}actualizador/codigos/${hc}.json`);
    if (!cod || cod.usuario !== b.usuario || cod.cliente !== b.cliente)
      return error(403, "codigo_invalido");
    if (!(Date.parse(cod.vence) > reloj().getTime())) return error(403, "codigo_vencido");

    const id = `eq_${azar(8)}`;
    // Marca de un solo uso, atómica: la segunda activación con el mismo código ve 412.
    const marca = await almacen.put(`${pref}erp_entrante/_codigos_usados/${hc}`,
      JSON.stringify({ id_equipo: id, usado: isoSeg(reloj()) }), { soloSiNoExiste: true });
    if (marca === "existe") return error(403, "codigo_usado");

    const equipo = {
      id_equipo: id, cliente: b.cliente, usuario: b.usuario, pub: { n: b.pub.n, e: b.pub.e },
      huella: b.huella, huella_hash: hh, alta: isoSeg(reloj()), codigo_hash: hc,
      emitido_por: cod.emitido_por ?? null, version: String(b.version ?? ""),
    };
    await almacen.put(`${pref}erp_entrante/_equipos/${id}.json`, JSON.stringify(equipo),
                      { soloSiNoExiste: true });
    log({ evento: "activar", cliente: b.cliente, usuario: b.usuario, id_equipo: id });
    return respuesta(200, { ok: true, id_equipo: id, hora_servidor: isoSeg(reloj()) });
  }

  async function corrida(b) {
    if (!RE_CLIENTE.test(b.cliente ?? "") || !RE_EQUIPO.test(b.id_equipo ?? "") ||
        !RE_NONCE.test(b.nonce ?? "") || !huellaValida(b.huella) || typeof b.ts !== "string")
      return error(400, "solicitud_invalida");
    if (!relojOk(b.ts)) return error(401, "reloj");
    const pref = `${b.cliente}/`;
    const equipo = await leerJson(`${pref}erp_entrante/_equipos/${b.id_equipo}.json`);
    if (!equipo || equipo.cliente !== b.cliente) return error(403, "equipo_desconocido");

    const hh = huellaHash(b.huella);
    if (!firmaValida(equipo.pub, `corrida|${b.cliente}|${b.id_equipo}|${b.ts}|${b.nonce}|${hh}`, b.firma))
      return error(401, "firma_invalida");

    // Cierra en vez de abrir: sin la lista de revocados, nadie corre.
    const rev = await leerJson(`${pref}actualizador/revocados.json`);
    if (!rev || !Array.isArray(rev.equipos)) return error(503, "no_configurado");

    const t = reloj();
    const corridaId = `${isoSeg(t).replace(/[-:]/g, "")}_${azar(3)}`;
    const negar = async (clave) => {
      await almacen.put(`${pref}erp_entrante/_negados/${corridaId}.json`, JSON.stringify({
        id_equipo: b.id_equipo, usuario: equipo.usuario, motivo: clave, huella: b.huella,
        huella_registrada: equipo.huella, fecha: isoSeg(t),
      }));
      log({ evento: "negado", motivo: clave, cliente: b.cliente, id_equipo: b.id_equipo });
      return error(403, clave);
    };
    if (rev.equipos.includes(b.id_equipo) ||
        (Array.isArray(rev.usuarios) && rev.usuarios.includes(equipo.usuario)))
      return negar("revocado");
    if (hh !== equipo.huella_hash) return negar("huella_cambiada");

    const plan = await leerJson(`${pref}actualizador/plan.json`);
    if (!plan || !Array.isArray(plan.objetivos)) return error(503, "no_configurado");

    const base = `${pref}erp_entrante/${b.id_equipo}/${corridaId}`;
    log({ evento: "corrida", cliente: b.cliente, id_equipo: b.id_equipo, corrida: corridaId });
    return respuesta(200, {
      ok: true, hora_servidor: isoSeg(t), corrida: corridaId,
      cada_min: Number.isFinite(plan.cada_min) ? plan.cada_min : 30,
      plan: { objetivos: plan.objetivos },
      urls: {
        datos: almacen.prefirmarPut(`${base}_datos.json`, vigenciaUrlSeg),
        reporte: almacen.prefirmarPut(`${base}_reporte.json`, vigenciaUrlSeg),
      },
    });
  }

  return async function manejar(evento) {
    try {
      const metodo = evento?.requestContext?.http?.method ?? evento?.httpMethod;
      const ruta = evento?.rawPath ?? evento?.path ?? "/";
      if (metodo !== "POST") return error(400, "solicitud_invalida");
      let texto = evento.body ?? "";
      if (evento.isBase64Encoded) texto = Buffer.from(texto, "base64").toString("utf8");
      if (texto.length > 20000) return error(400, "solicitud_invalida");
      let b;
      try { b = JSON.parse(texto.replace(/^﻿/, "")); } catch { return error(400, "solicitud_invalida"); }
      if (!b || typeof b !== "object") return error(400, "solicitud_invalida");
      if (ruta === "/activar") return await activar(b);
      if (ruta === "/corrida") return await corrida(b);
      return error(400, "solicitud_invalida");
    } catch (e) {
      log({ evento: "error", mensaje: String(e?.message ?? e) });
      return error(500, "interno");
    }
  };
}

// ── punto de entrada de Lambda ───────────────────────────────────────────────
let manejador = null;
export async function handler(evento) {
  if (!manejador) {
    const region = process.env.AWS_REGION || "us-east-1";
    manejador = crearPuerta({
      almacen: almacenS3({
        bucket: process.env.BUCKET, region,
        cred: () => ({
          accessKeyId: process.env.AWS_ACCESS_KEY_ID,
          secretAccessKey: process.env.AWS_SECRET_ACCESS_KEY,
          sessionToken: process.env.AWS_SESSION_TOKEN,
        }),
      }),
      vigenciaUrlSeg: Number(process.env.VIGENCIA_URL_SEG) || 600,
      toleranciaRelojSeg: Number(process.env.TOLERANCIA_RELOJ_SEG) || 900,
    });
  }
  return manejador(evento);
}
