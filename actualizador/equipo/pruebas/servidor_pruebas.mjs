// Servidor para las pruebas del actualizador del equipo, sin AWS ni SAP.
//
//   node actualizador/equipo/pruebas/servidor_pruebas.mjs <puerto_puerta> <puerto_sap>
//
// - La puerta usa la lógica real de la Lambda (crearPuerta de ../../lambda/index.mjs) con un S3 en
//   memoria, igual que servidor_local.mjs, y además deja LEER lo subido (GET /s3/<clave>).
// - El SAP falso imita a SAP B1 Service Layer: /Login con galleta B1SESSION, /Invoices y
//   /PurchaseInvoices con $filter, $select, $top y $skip, y un tope de página como el de SAP (20).
// Controles (POST, solo para las pruebas):
//   /_codigo?c=<código>          siembra otro código de activación
//   /_plan?sap=<url>&vps=1&cada=15   cambia el plan: la URL del ERP (un puerto cerrado = sin VPN; sin
//                                    sap, la de siempre), config.vps (modo servidor) y cada_min
//   /_sap?tope=20&ar=45&ap=0&nextlink=1&expira=1   comportamiento del SAP falso
//   /_s3falla?datos=1            los PUT de datos.json responden 500
//   /_revocar?equipo=…  /_huella?equipo=…           como servidor_local.mjs
//   GET /_sap_cuentas            logins, logouts y páginas servidas
import http from "node:http";
import crypto from "node:crypto";
import { crearPuerta } from "../../lambda/index.mjs";

const PUERTO = Number(process.argv[2] ?? 18790);
const PUERTO_SAP = Number(process.argv[3] ?? 18791);
const CLI = "prueba", USR = "ana.perez";
const sha = (s) => crypto.createHash("sha256").update(s, "utf8").digest("hex");
const base = `http://127.0.0.1:${PUERTO}`;

const m = new Map();
let s3FallaDatos = false;
const almacen = {
  async get(k) { return m.has(k) ? m.get(k) : null; },
  async put(k, t, { soloSiNoExiste = false } = {}) {
    if (soloSiNoExiste && m.has(k)) return "existe";
    m.set(k, t); return "ok";
  },
  prefirmarPut(k) { return `${base}/s3/${encodeURIComponent(k)}`; },
};
const sembrarCodigo = (c) => m.set(`${CLI}/actualizador/codigos/${sha(c)}.json`, JSON.stringify({
  cliente: CLI, usuario: USR, emitido_por: USR, vence: new Date(Date.now() + 864e5).toISOString() }));
const plan = (sap, vps = false, cada = 30) => m.set(`${CLI}/actualizador/plan.json`, JSON.stringify({ cada_min: cada, objetivos: [{
  id_conexion: "c_prueba", erp_type: "sap_b1_service_layer", empresa: "PR",
  config: { url: sap, company: "PRUEBA_DB", ssl_verify: true, ...(vps ? { vps: true } : {}) },
  extraccion: {
    familia: "http_odata",
    login: { ruta: "/Login", cuerpo: { CompanyDB: "{company}", UserName: "{user}", Password: "{password}" }, cookie: "B1SESSION" },
    logout: { ruta: "/Logout" },
    libros: {
      AR: { ruta: "/Invoices", filtro: "DocumentStatus eq 'bost_Open'", campos: ["DocNum", "CardCode", "DocTotal"] },
      AP: { ruta: "/PurchaseInvoices", filtro: "DocumentStatus eq 'bost_Open'", campos: ["DocNum", "CardCode", "DocTotal"] },
    },
    pagina: 500, conexion_seg: 2, pagina_seg: 8 } }] }));
sembrarCodigo("codigo-de-prueba-0123456789abcdef");
m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [], usuarios: [] }));
const SAP_URL = `http://127.0.0.1:${PUERTO_SAP}/b1s/v1`;
plan(SAP_URL);

const puerta = crearPuerta({ almacen });
const leer = (req) => new Promise((ok) => { const c = []; req.on("data", (d) => c.push(d)); req.on("end", () => ok(Buffer.concat(c).toString("utf8"))); });
const json = (res, code, obj) => { res.writeHead(code, { "content-type": "application/json" }); res.end(JSON.stringify(obj)); };

http.createServer(async (req, res) => {
  const u = new URL(req.url, base);
  const cuerpo = await leer(req);
  const q = (k) => u.searchParams.get(k);
  if (u.pathname.startsWith("/s3/")) {
    const k = decodeURIComponent(u.pathname.slice(4));
    if (req.method === "PUT") {
      if (s3FallaDatos && /\/datos|datos\.json$|_datos/.test(k)) { res.writeHead(500); return res.end(); }
      if (req.headers["content-type"] !== "application/json") { res.writeHead(403); return res.end("content-type"); }
      m.set(k, cuerpo); res.writeHead(200); return res.end();
    }
    if (!m.has(k)) { res.writeHead(404); return res.end(); }
    res.writeHead(200, { "content-type": "application/json" }); return res.end(m.get(k));
  }
  if (u.pathname === "/_estado") return json(res, 200, [...m].map(([k, v]) => ({ clave: k, bytes: v.length })));
  if (u.pathname === "/_codigo") { sembrarCodigo(q("c")); return json(res, 200, { ok: true }); }
  if (u.pathname === "/_plan") { plan(q("sap") || SAP_URL, q("vps") === "1", Number(q("cada")) || 30); return json(res, 200, { ok: true }); }
  if (u.pathname === "/_s3falla") { s3FallaDatos = q("datos") === "1"; return json(res, 200, { ok: true }); }
  if (u.pathname === "/_sap") { Object.assign(sap, Object.fromEntries([...u.searchParams].map(([k, v]) => [k, Number(v)]))); sap.cuentas = { login: 0, logout: 0, paginas: 0 }; return json(res, 200, sap); }
  if (u.pathname === "/_sap_cuentas") return json(res, 200, sap.cuentas);
  const equipo = q("equipo");
  if (u.pathname === "/_revocar") {
    m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [equipo], usuarios: [] }));
    return json(res, 200, { ok: true });
  }
  if (u.pathname === "/_huella") {
    const k = `${CLI}/erp_entrante/_equipos/${equipo}.json`;
    const e = JSON.parse(m.get(k)); e.huella_hash = "0".repeat(64); m.set(k, JSON.stringify(e));
    return json(res, 200, { ok: true });
  }
  const r = await puerta({ rawPath: u.pathname, requestContext: { http: { method: req.method } }, body: cuerpo });
  res.writeHead(r.statusCode, r.headers); res.end(r.body);
}).listen(PUERTO, "127.0.0.1");

// ---- SAP falso ----
const sap = { tope: 20, ar: 45, ap: 0, nextlink: 1, expira: 0, cuentas: { login: 0, logout: 0, paginas: 0 } };
const sesiones = new Set();
let expiroYa = false;
// Filas con la forma de SAP B1 Service Layer: fechas ISO (algunas vencen después de hoy), moneda MXP o
// USD, montos numéricos, PaidToDate menor que DocTotal.
const dia = (d) => new Date(Date.now() + d * 864e5).toISOString().slice(0, 10);
const fila = (i) => {
  const usd = i % 5 === 4, total = 1000 + 37.25 * i;
  return { DocNum: 1000 + i, NumAtCard: `F-${2000 + i}`, CardCode: `C${i}`, CardName: `Cliente de prueba ${i}`,
    FederalTaxID: `XAXX0101010${String(i % 10)}`, DocDate: dia(-40 + (i % 20)), DocDueDate: dia(-10 + (i % 30)),
    DocCurrency: usd ? "USD" : "MXP", DocTotal: usd ? total * 18 : total, DocTotalFc: usd ? total : 0,
    PaidToDate: i % 3 === 0 ? Math.round(total * 0.25 * 100) / 100 : 0, Extra: "no pedido" };
};
http.createServer(async (req, res) => {
  const u = new URL(req.url, "http://x");
  const cuerpo = await leer(req);
  const ruta = u.pathname.replace(/^\/b1s\/v1/, "");
  const galleta = /B1SESSION=([^;]+)/.exec(req.headers.cookie ?? "")?.[1];
  if (req.method === "POST" && ruta === "/Login") {
    sap.cuentas.login++;
    let b; try { b = JSON.parse(cuerpo); } catch { return json(res, 400, { error: "json" }); }
    if (b.CompanyDB !== "PRUEBA_DB" || b.Password !== "clave-sap-buena" || b.UserName !== "manager")
      return json(res, 401, { error: { code: 100000027, message: "Fail to get DB Credentials from SLD" } });
    const s = crypto.randomUUID(); sesiones.add(s); expiroYa = false;
    res.writeHead(200, { "content-type": "application/json", "set-cookie": [`B1SESSION=${s}; path=/b1s; HttpOnly`, "ROUTEID=.node1; path=/b1s"] });
    return res.end(JSON.stringify({ SessionId: s, Version: "1000", SessionTimeout: 30 }));
  }
  if (req.method === "POST" && ruta === "/Logout") { sap.cuentas.logout++; sesiones.delete(galleta); res.writeHead(204); return res.end(); }
  if (req.method === "GET" && (ruta === "/Invoices" || ruta === "/PurchaseInvoices")) {
    if (!galleta || !sesiones.has(galleta)) return json(res, 401, { error: { message: "Invalid session" } });
    if (req.headers["b1s-caseinsensitive"] !== "true") return json(res, 400, { error: "falta B1S-CaseInsensitive" });
    if (u.searchParams.get("$filter") !== "DocumentStatus eq 'bost_Open'") return json(res, 400, { error: "filtro" });
    // $select: los campos que pida el plan (los de las pruebas o la lista completa del registro).
    const campos = (u.searchParams.get("$select") ?? "").split(",").filter(Boolean);
    if (!campos.includes("DocNum")) return json(res, 400, { error: "select" });
    const skip = Number(u.searchParams.get("$skip") ?? 0), top = Number(u.searchParams.get("$top") ?? 20);
    if (sap.expira && skip > 0 && !expiroYa) { expiroYa = true; sesiones.delete(galleta); return json(res, 401, { error: { message: "Invalid session" } }); }
    sap.cuentas.paginas++;
    const total = ruta === "/Invoices" ? sap.ar : sap.ap;
    const n = Math.max(0, Math.min(top, sap.tope, total - skip));
    const value = Array.from({ length: n }, (_, i) => {
      const f = fila(skip + i);
      return Object.fromEntries(campos.filter((c) => c in f).map((c) => [c, f[c]])); });
    const r = { "odata.metadata": "x", value };
    if (sap.nextlink && skip + n < total) r["@odata.nextLink"] = `${ruta.slice(1)}?$skip=${skip + n}`;
    return json(res, 200, r);
  }
  json(res, 404, { error: "ruta" });
}).listen(PUERTO_SAP, "127.0.0.1", () => console.log(`listo puerta ${PUERTO} sap ${PUERTO_SAP}`));
