// =============================================================================
// scripts/vigilante/sostener.mjs  (VEL: the start-up remedy before AWS)
// Keeps ONE connection open to HopDesk's sign-in page on shinyapps during
// office hours (Mexico, Mon-Fri 7:50-20:00), so the app's R process never
// sees zero connections and never dies. Its first real session costs ~2 min
// in a new process and ~3 s in a warm one
// (hopdesk_coord/tablas/reportes/VEL_arranque_20261207.md).
//   - Headless Chrome (preinstalled on GitHub's ubuntu runners), driven over
//     the DevTools protocol with Node's own WebSocket (Node 22+).
//   - No user, no password, no data: it only opens the sign-in page and asks,
//     once a minute, whether Shiny is still connected; after 3 misses it
//     reloads the page.
//   - THE LOG IS PUBLIC: it prints only "evento=<name> [n=<count>]". Never
//     the URL, never a page's text, never an error message.
//   - The URL comes from the VIGILANTE_URL secret. No secret (or not https)
//     = off: it prints evento=apagado and ends. That is the off switch.
//   - Holds at most 340 min (a GitHub job lasts at most 6 h) and never past
//     20:00 Mexico. .github/workflows/vigilante.yml chains the runs.
// =============================================================================
import { spawn } from 'node:child_process';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';

const ZONA = 'America/Mexico_City';   // no daylight saving since 2022
export const DESDE = 7 * 60 + 50, HASTA = 20 * 60, MAX_MIN = 340;
const DIAS = ['Mon', 'Tue', 'Wed', 'Thu', 'Fri'];
const PUERTO = 9222, CADA_MS = 60000, FALLAS_PARA_RECARGAR = 3;

export function horaMexico(fecha = new Date()) {
  const p = Object.fromEntries(new Intl.DateTimeFormat('en-US', {
    timeZone: ZONA, weekday: 'short', hour: '2-digit', minute: '2-digit', hourCycle: 'h23'
  }).formatToParts(fecha).map(x => [x.type, x.value]));
  return { dia: p.weekday, minutos: Number(p.hour) * 60 + Number(p.minute) };
}

// Minutes this run may hold the connection from `fecha` (0 = out of hours).
export function minutosRestantes(fecha = new Date()) {
  const { dia, minutos } = horaMexico(fecha);
  if (!DIAS.includes(dia) || minutos < DESDE || minutos >= HASTA) return 0;
  return Math.min(HASTA - minutos, MAX_MIN);
}

const evento = (e, n) => console.log(n === undefined ? `evento=${e}` : `evento=${e} n=${n}`);
const dormir = ms => new Promise(r => setTimeout(r, ms));

// A minimal DevTools client: send(method, params) -> result, with a timeout.
async function conectarCdp() {
  let pagina = null;
  for (let i = 0; i < 60 && !pagina; i++) {
    try {
      const lista = await (await fetch(`http://127.0.0.1:${PUERTO}/json/list`)).json();
      pagina = lista.find(t => t.type === 'page') || null;
    } catch { /* Chrome not up yet */ }
    if (!pagina) await dormir(500);
  }
  if (!pagina) throw new Error('sin chrome');
  const ws = new WebSocket(pagina.webSocketDebuggerUrl);
  await new Promise((ok, mal) => { ws.onopen = ok; ws.onerror = mal; });
  let id = 0; const espera = new Map();
  ws.onmessage = m => {
    const d = JSON.parse(m.data);
    if (d.id && espera.has(d.id)) { espera.get(d.id)(d); espera.delete(d.id); }
  };
  const send = (method, params = {}) => new Promise((ok, mal) => {
    const n = ++id;
    const t = setTimeout(() => { espera.delete(n); mal(new Error('tiempo')); }, 15000);
    espera.set(n, d => { clearTimeout(t); d.error ? mal(new Error('cdp')) : ok(d.result); });
    ws.send(JSON.stringify({ id: n, method, params }));
  });
  return { send, cerrar: () => { try { ws.close(); } catch { /* already closed */ } } };
}

async function main() {
  const url = process.env.VIGILANTE_URL || '';
  if (!/^https:\/\/\S+$/.test(url)) { evento('apagado'); return 0; }
  const minutos = minutosRestantes();
  if (!minutos) { evento('fuera_de_horario'); return 0; }
  const fin = Date.now() + minutos * 60000;
  const dir = mkdtempSync(join(tmpdir(), 'vig-'));
  const chrome = spawn(process.env.CHROME || 'google-chrome', [
    '--headless=new', '--no-sandbox', '--disable-gpu', '--no-first-run',
    '--disable-background-networking', `--remote-debugging-port=${PUERTO}`,
    `--user-data-dir=${dir}`, 'about:blank'], { stdio: 'ignore' });
  let cdp = null;
  try {
    cdp = await conectarCdp();
    await cdp.send('Page.navigate', { url });
    evento('abierta', minutos);
    let vueltas = 0, fallas = 0, recargas = 0;
    while (Date.now() < fin) {
      await dormir(Math.min(CADA_MS, Math.max(0, fin - Date.now())));
      if (Date.now() >= fin) break;
      vueltas++;
      const r = await cdp.send('Runtime.evaluate', {
        expression: '!!(window.Shiny && Shiny.shinyapp && Shiny.shinyapp.isConnected())',
        returnByValue: true
      }).catch(() => null);
      if (r && r.result && r.result.value === true) {
        fallas = 0;
        if (vueltas % 30 === 0) evento('conectada', vueltas);
        continue;
      }
      if (++fallas >= FALLAS_PARA_RECARGAR) {
        fallas = 0; recargas++;
        evento('recarga', recargas);
        await cdp.send('Page.navigate', { url }).catch(() => null);
      }
    }
    evento('fin', vueltas);
    return 0;
  } catch {
    evento('error');   // never the message: it could carry the URL
    return 1;
  } finally {
    if (cdp) cdp.cerrar();
    try { chrome.kill('SIGTERM'); } catch { /* already gone */ }
    await dormir(1000);
    try { rmSync(dir, { recursive: true, force: true }); } catch { /* Chrome still letting go */ }
  }
}

if (process.argv[1] && import.meta.url === pathToFileURL(process.argv[1]).href) {
  main().then(c => process.exit(c), () => { evento('error'); process.exit(1); });
}
