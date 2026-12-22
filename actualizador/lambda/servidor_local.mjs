// Puerta de entrada local, para probar el actualizador del equipo sin AWS.
//
//   node actualizador/lambda/servidor_local.mjs [puerto] [url_del_sap]
//
// Usa la misma lógica que la Lambda (crearPuerta) con un S3 en memoria.
// - Siembra el cliente "prueba", el usuario "ana.perez" y el código de
//   activación "codigo-de-prueba-0123456789abcdef" (vence en 24 h).
// - Las "URLs prefirmadas" apuntan a este servidor: PUT /s3/<clave>.
// - GET /_estado lista lo que hay en el S3 en memoria (claves y tamaños).
// - POST /_revocar?equipo=eq_… revoca un equipo; POST /_huella?equipo=eq_… cambia
//   la huella registrada para simular otra máquina.
import http from "node:http";
import crypto from "node:crypto";
import { crearPuerta } from "./index.mjs";

const PUERTO = Number(process.argv[2] ?? 8790);
const SAP = process.argv[3] ?? "http://127.0.0.1:8791/b1s/v1";
const CLI = "prueba", USR = "ana.perez", COD = "codigo-de-prueba-0123456789abcdef";
const sha = (s) => crypto.createHash("sha256").update(s, "utf8").digest("hex");

const m = new Map();
const base = `http://127.0.0.1:${PUERTO}`;
const almacen = {
  async get(k) { return m.has(k) ? m.get(k) : null; },
  async put(k, t, { soloSiNoExiste = false } = {}) {
    if (soloSiNoExiste && m.has(k)) return "existe";
    m.set(k, t); return "ok";
  },
  prefirmarPut(k) { return `${base}/s3/${encodeURIComponent(k)}`; },
};
m.set(`${CLI}/actualizador/codigos/${sha(COD)}.json`, JSON.stringify({
  cliente: CLI, usuario: USR, emitido_por: USR,
  vence: new Date(Date.now() + 864e5).toISOString() }));
m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [], usuarios: [] }));
m.set(`${CLI}/actualizador/plan.json`, JSON.stringify({ cada_min: 30, objetivos: [{
  id_conexion: "c_prueba", erp_type: "sap_b1_service_layer", empresa: "PR",
  config: { url: SAP, company: "PRUEBA_DB", ssl_verify: true },
  extraccion: {
    familia: "http_odata",
    login: { ruta: "/Login", cuerpo: { CompanyDB: "{company}", UserName: "{user}", Password: "{password}" }, cookie: "B1SESSION" },
    logout: { ruta: "/Logout" },
    libros: {
      AR: { ruta: "/Invoices", filtro: "DocumentStatus eq 'bost_Open'", campos: ["DocNum", "CardCode", "DocTotal"] },
      AP: { ruta: "/PurchaseInvoices", filtro: "DocumentStatus eq 'bost_Open'", campos: ["DocNum", "CardCode", "DocTotal"] },
    },
    pagina: 500, conexion_seg: 3, pagina_seg: 8 } }] }));

const puerta = crearPuerta({ almacen });
const leer = (req) => new Promise((ok) => { const c = []; req.on("data", (d) => c.push(d)); req.on("end", () => ok(Buffer.concat(c).toString("utf8"))); });

http.createServer(async (req, res) => {
  const u = new URL(req.url, base);
  const cuerpo = await leer(req);
  console.log(new Date().toISOString(), req.method, u.pathname);
  if (req.method === "PUT" && u.pathname.startsWith("/s3/")) {
    m.set(decodeURIComponent(u.pathname.slice(4)), cuerpo); res.writeHead(200); return res.end();
  }
  if (u.pathname === "/_estado") {
    res.writeHead(200, { "content-type": "application/json" });
    return res.end(JSON.stringify([...m].map(([k, v]) => ({ clave: k, bytes: v.length })), null, 1));
  }
  const equipo = u.searchParams.get("equipo");
  if (u.pathname === "/_revocar") {
    m.set(`${CLI}/actualizador/revocados.json`, JSON.stringify({ equipos: [equipo], usuarios: [] }));
    res.writeHead(200); return res.end("revocado");
  }
  if (u.pathname === "/_huella") {
    const k = `${CLI}/erp_entrante/_equipos/${equipo}.json`;
    const e = JSON.parse(m.get(k)); e.huella_hash = "0".repeat(64); m.set(k, JSON.stringify(e));
    res.writeHead(200); return res.end("huella cambiada");
  }
  const r = await puerta({ rawPath: u.pathname, requestContext: { http: { method: req.method } }, body: cuerpo });
  res.writeHead(r.statusCode, r.headers); res.end(r.body);
}).listen(PUERTO, "127.0.0.1", () =>
  console.log(`Puerta local en ${base} — cliente ${CLI}, usuario ${USR}, código ${COD}, SAP ${SAP}`));
