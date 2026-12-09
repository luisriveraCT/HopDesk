// =============================================================================
// scripts/vigilante/sostener.mjs  (VEL: the start-up remedy before AWS)
// Keeps ONE connection open to HopDesk's sign-in page on shinyapps during
// office hours (Mexico, Mon-Fri 7:50-20:00), so the app's R process never
// sees zero connections and never dies. Its first real session costs ~2 min
// in a new process (hopdesk_coord/tablas/reportes/VEL_arranque_20261207.md).
//   - Headless Chrome (preinstalled on GitHub's ubuntu runners), driven over
//     the DevTools protocol with Node's own WebSocket (Node 22+).
//   - No user, no password, no data: it only opens the sign-in page and asks,
//     once a minute, whether Shiny is still connected; after 3 misses it
//     reloads the page.
//   - THE LOG IS PUBLIC: it prints only "evento=<name> [n=<count>]". Never
//     the URL, the token, a run id, a page's text or an error message.
//   - The URL comes from the VIGILANTE_URL secret. No secret (or not https)
//     = off: it prints evento=apagado and ends. That is the off switch.
//
// The relay (VEL-VIGILANTE2). GitHub's crons came hours late on 2026-12-08,
// so the day no longer depends on them:
//   - A run that starts on a weekday before 7:50 waits (without Chrome) and
//     opens at 7:50, as long as it keeps at least an hour to hold.
//   - A job holds at most MAX_MIN (a GitHub job lasts at most 6 h). TRASLAPE
//     minutes before its end, if the window goes on, it dispatches the next
//     run (workflow_dispatch with the job's own token) and keeps holding, so
//     the two overlap: the R process dies 30-60 s after its last connection,
//     so a relay with a gap would pay the cold start anyway.
//   - Anti-runaway, both hard: never a dispatch outside the window, and at
//     most TOPE_RELEVOS dispatched runs per Mexico day, counted through the
//     API (manual ones count too). Over it: evento=tope and no dispatch. If
//     the count cannot be read, no dispatch either.
//   - Duplicates: at start, a run that finds an older run of this workflow
//     still in progress with more than UMBRAL_MIN left yields
//     (evento=duplicado). The relay itself finds its predecessor in its last
//     minutes, so it stays.
//   - No token = the old behaviour: holds what it can, no relay, no checks.
// =============================================================================
import { spawn } from 'node:child_process';
import { mkdtempSync, rmSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { pathToFileURL } from 'node:url';

const ZONA = 'America/Mexico_City';   // UTC-6, no daylight saving since 2022
export const DESDE = 7 * 60 + 50, HASTA = 20 * 60, MAX_MIN = 340;
export const MIN_SOSTENER = 60, TRASLAPE = 10, UMBRAL_MIN = 15, TOPE_RELEVOS = 4;
const DIAS = ['Mon', 'Tue', 'Wed', 'Thu', 'Fri'];
const PUERTO = 9222, CADA_MS = 60000, FALLAS_PARA_RECARGAR = 3;
const INTENTOS = 3, PAUSA_INTENTO_MS = 20000;

export function horaMexico(fecha = new Date()) {
  const p = Object.fromEntries(new Intl.DateTimeFormat('en-US', {
    timeZone: ZONA, weekday: 'short', hour: '2-digit', minute: '2-digit', hourCycle: 'h23'
  }).formatToParts(fecha).map(x => [x.type, x.value]));
  return { dia: p.weekday, minutos: Number(p.hour) * 60 + Number(p.minute) };
}

// Minutes left in today's window at `fecha` (0 = outside it).
export function minutosDeVentana(fecha = new Date()) {
  const { dia, minutos } = horaMexico(fecha);
  if (!DIAS.includes(dia) || minutos < DESDE || minutos >= HASTA) return 0;
  return HASTA - minutos;
}

// What a run that starts at `fecha` does: wait `espera` minutes, then hold
// `sostener` minutes. null = nothing to do today (weekend, after 20:00, or
// too early to keep an hour of holding inside the job's MAX_MIN).
export function planear(fecha = new Date()) {
  const { dia, minutos } = horaMexico(fecha);
  if (!DIAS.includes(dia) || minutos >= HASTA) return null;
  const espera = Math.max(0, DESDE - minutos);
  if (espera > MAX_MIN - MIN_SOSTENER) return null;
  return { espera, sostener: Math.min(HASTA - Math.max(minutos, DESDE), MAX_MIN - espera) };
}

// The run's instants (ms) from its start and plan: open Chrome, dispatch the
// relay (TRASLAPE before the end, so the two overlap) and let go.
export function momentos(arranqueMs, plan) {
  const abrir = arranqueMs + plan.espera * 60000;
  const fin = abrir + plan.sostener * 60000;
  return { abrir, fin, relevoEn: fin - TRASLAPE * 60000 };
}

// 00:00 Mexico of `fecha`'s Mexico day, as an ISO instant (UTC-6).
export function inicioDiaMexico(fecha = new Date()) {
  const d = new Intl.DateTimeFormat('en-CA', { timeZone: ZONA, year: 'numeric', month: '2-digit', day: '2-digit' }).format(fecha);
  return `${d}T06:00:00Z`;
}

// Does this run yield to an older one? `corridas` = runs in progress
// [{id, inicio(ms)}]; an older run (earlier start, then lower id) with more
// than UMBRAL_MIN of its MAX_MIN left keeps the turn.
export function cedeTurno(corridas, miId, ahoraMs) {
  const yo = corridas.find(c => c.id === miId) || { id: miId, inicio: ahoraMs };
  return corridas.some(c => c.id !== miId &&
    (c.inicio < yo.inicio || (c.inicio === yo.inicio && c.id < miId)) &&
    MAX_MIN - (ahoraMs - c.inicio) / 60000 > UMBRAL_MIN);
}

// The relay decision at `ahora` for a run that holds until `fin`.
//   'fuera'       outside the window, or too close to 20:00: never dispatch
//   'innecesario' this run already holds until 20:00
//   'sin_conteo'  the day's count could not be read: no dispatch
//   'tope'        TOPE_RELEVOS dispatched runs today already
//   'relevo'      dispatch the next run
export function decidirRelevo({ ahora, fin, despachosHoy }) {
  const ventana = minutosDeVentana(ahora);
  if (ventana <= TRASLAPE + 5) return 'fuera';
  if ((fin.getTime() - ahora.getTime()) / 60000 >= ventana - 1) return 'innecesario';
  if (!Number.isInteger(despachosHoy)) return 'sin_conteo';
  if (despachosHoy >= TOPE_RELEVOS) return 'tope';
  return 'relevo';
}

// GitHub's API for this workflow, with the job's own token. null without a
// token or a valid repository name. Errors throw without their text.
export function crearApi(env, f = globalThis.fetch) {
  const token = env.VIGILANTE_TOKEN || '', repo = env.GITHUB_REPOSITORY || '';
  if (!token || !/^[\w.-]+\/[\w.-]+$/.test(repo)) return null;
  const base = `${env.GITHUB_API_URL || 'https://api.github.com'}/repos/${repo}/actions/workflows/vigilante.yml`;
  const headers = {
    Authorization: `Bearer ${token}`, Accept: 'application/vnd.github+json',
    'X-GitHub-Api-Version': '2022-11-28', 'User-Agent': 'vigilante'
  };
  const pedir = async (ruta, extra = {}) => {
    const r = await f(base + ruta, { headers, signal: AbortSignal.timeout(15000), ...extra });
    if (!r.ok) throw new Error('api');
    return r;
  };
  return {
    async enCurso() {
      const j = await (await pedir('/runs?status=in_progress&per_page=50')).json();
      return (j.workflow_runs || []).map(x => ({ id: x.id, inicio: Date.parse(x.run_started_at || x.created_at) }));
    },
    async despachosDesde(iso) {
      const j = await (await pedir(`/runs?event=workflow_dispatch&per_page=1&created=${encodeURIComponent('>=' + iso)}`)).json();
      if (!Number.isInteger(j.total_count)) throw new Error('api');
      return j.total_count;
    },
    async despachar(ref) {
      await pedir('/dispatches', { method: 'POST', body: JSON.stringify({ ref }) });
    }
  };
}

const contarHoy = (api, ahora) => api.despachosDesde(inicioDiaMexico(ahora)).catch(() => null);

// At start: 'sigue', 'duplicado', or 'tope' (a dispatched run in a day that
// is already over the cap ends at once: a loop stops itself). An API that
// does not answer does not stop the run: holding is harmless, relaying is not.
export async function revisarInicio({ api, ahora, miId, disparo }) {
  if (!api) return { evento: 'sigue' };
  const corridas = await api.enCurso().catch(() => null);
  if (corridas && cedeTurno(corridas, miId, ahora.getTime())) return { evento: 'duplicado' };
  if (disparo === 'workflow_dispatch') {
    const n = await contarHoy(api, ahora);
    if (Number.isInteger(n) && n > TOPE_RELEVOS) return { evento: 'tope', n };
  }
  return { evento: 'sigue' };
}

const dormir = ms => new Promise(r => setTimeout(r, Math.max(0, ms)));

// Dispatch the next run if decidirRelevo allows it, up to INTENTOS times.
// Before each retry it counts again: a POST that failed on our side but
// reached GitHub shows up as one more run, and then it stops.
// Returns { evento, n } for the log; evento null = nothing to print.
export async function intentarRelevo({ api, reloj = () => new Date(), fin, ref, pausa = dormir }) {
  let n = await contarHoy(api, reloj());
  const d = decidirRelevo({ ahora: reloj(), fin, despachosHoy: n });
  if (d === 'fuera' || d === 'innecesario') return { evento: null };
  if (d === 'sin_conteo') return { evento: 'relevo_fallido' };
  if (d === 'tope') return { evento: 'tope', n };
  const antes = n;
  for (let i = 1; i <= INTENTOS; i++) {
    if (i > 1) {
      await pausa(PAUSA_INTENTO_MS);
      n = await contarHoy(api, reloj());
      if (Number.isInteger(n) && n > antes) return { evento: 'relevo', n };
      // n <= antes < TOPE_RELEVOS here, so only the window or a lost count
      // can stop the retry: both fail closed.
      if (decidirRelevo({ ahora: reloj(), fin, despachosHoy: n }) !== 'relevo') return { evento: 'relevo_fallido' };
    }
    try { await api.despachar(ref); return { evento: 'relevo', n: antes + 1 }; } catch { /* retry */ }
  }
  return { evento: 'relevo_fallido' };
}

const evento = (e, n) => console.log(n === undefined ? `evento=${e}` : `evento=${e} n=${n}`);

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
  const arranque = new Date();
  const plan = planear(arranque);
  if (!plan) { evento('fuera_de_horario'); return 0; }
  const api = crearApi(process.env);
  const inicio = await revisarInicio({
    api, ahora: arranque, miId: Number(process.env.GITHUB_RUN_ID), disparo: process.env.GITHUB_EVENT_NAME
  });
  if (inicio.evento !== 'sigue') { evento(inicio.evento, inicio.n); return 0; }
  const { abrir, fin, relevoEn } = momentos(arranque.getTime(), plan);
  if (plan.espera > 0) {
    evento('espera', plan.espera);
    await dormir(abrir - Date.now());
  }
  let relevoHecho = !api;
  const dir = mkdtempSync(join(tmpdir(), 'vig-'));
  const chrome = spawn(process.env.CHROME || 'google-chrome', [
    '--headless=new', '--no-sandbox', '--disable-gpu', '--no-first-run',
    '--disable-background-networking', `--remote-debugging-port=${PUERTO}`,
    `--user-data-dir=${dir}`, 'about:blank'], { stdio: 'ignore' });
  let cdp = null;
  try {
    cdp = await conectarCdp();
    await cdp.send('Page.navigate', { url });
    evento('abierta', plan.sostener);
    let vueltas = 0, fallas = 0, recargas = 0;
    while (Date.now() < fin) {
      await dormir(Math.min(CADA_MS, fin - Date.now()));
      if (Date.now() >= fin) break;
      vueltas++;
      if (!relevoHecho && Date.now() >= relevoEn) {
        relevoHecho = true;   // one attempt per run, whatever the outcome
        const rel = await intentarRelevo({ api, fin: new Date(fin), ref: process.env.GITHUB_REF_NAME || 'master' })
          .catch(() => ({ evento: 'relevo_fallido' }));
        if (rel.evento) evento(rel.evento, rel.n);
      }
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
