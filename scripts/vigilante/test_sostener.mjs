// node scripts/vigilante/test_sostener.mjs  -- sostener.mjs's decisions with
// fixed instants (Mexico = UTC-6, no daylight saving) and a fake GitHub API:
// the window, the plan (wait + hold), who yields, and the relay with its two
// hard stops (never outside the window, at most TOPE_RELEVOS a day).
// Also run by tests/test_vigilante.R.
import {
  minutosDeVentana, planear, momentos, horaMexico, inicioDiaMexico, cedeTurno,
  decidirRelevo, crearApi, revisarInicio, intentarRelevo, TOPE_RELEVOS, MAX_MIN
} from './sostener.mjs';

let pass = 0, fail = 0;
const ok = (label, cond) => { if (cond) { pass++; console.log(' PASS:', label); } else { fail++; console.log(' FAIL:', label); } };
const D = iso => new Date(iso);
const v = iso => minutosDeVentana(D(iso));
const p = iso => planear(D(iso));
const igual = (a, b) => JSON.stringify(a) === JSON.stringify(b);

// -- the window ---------------------------------------------------------------
ok('lunes 8:00 MX -> 720 min de ventana', v('2026-12-07T14:00:00Z') === 720);
ok('lunes 7:49 MX -> fuera', v('2026-12-07T13:49:00Z') === 0);
ok('viernes 17:00 MX -> 180', v('2026-12-11T23:00:00Z') === 180);
ok('lunes 20:00 MX -> fuera', v('2026-12-08T02:00:00Z') === 0);
ok('sábado 12:00 MX -> fuera', v('2026-12-12T18:00:00Z') === 0);
ok('medianoche en formato 0-23, no 24', horaMexico(D('2026-12-08T06:00:00Z')).minutos === 0);

// -- the plan -----------------------------------------------------------------
ok('lunes 8:00 MX: sin espera, 340', igual(p('2026-12-07T14:00:00Z'), { espera: 0, sostener: 340 }));
ok('lunes 7:07 MX (cron 13:07Z): espera 43, sostiene 297', igual(p('2026-12-07T13:07:00Z'), { espera: 43, sostener: 297 }));
ok('martes 4:52 MX (corrida de 10:52Z): espera 178, sostiene 162', igual(p('2026-12-09T10:52:00Z'), { espera: 178, sostener: 162 }));
ok('martes 3:23 MX: espera 267, sostiene 73', igual(p('2026-12-08T09:23:00Z'), { espera: 267, sostener: 73 }));
ok('martes 1:03 MX (07:03Z): demasiado temprano -> nada', p('2026-12-08T07:03:00Z') === null);
ok('viernes 17:00 MX: sostiene hasta las 20:00 (180)', igual(p('2026-12-11T23:00:00Z'), { espera: 0, sostener: 180 }));
ok('lunes 20:00 MX -> nada', p('2026-12-08T02:00:00Z') === null);
ok('sábado 6:00 MX -> nada aunque falte poco para 7:50', p('2026-12-12T12:00:00Z') === null);
ok('domingo 23:00 MX -> nada', p('2026-12-14T05:00:00Z') === null);
ok('espera + sostener nunca pasa de MAX_MIN', [...Array(24 * 7).keys()].every(h => {
  const x = planear(new Date(Date.UTC(2026, 11, 7, h % 24) + Math.floor(h / 24) * 864e5));
  return x === null || (x.espera + x.sostener <= MAX_MIN && x.sostener > 0);
}));
const mo = momentos(Date.parse('2026-12-09T10:52:00Z'), { espera: 178, sostener: 162 });
ok('momentos: abre a las 7:50 MX, suelta a las 10:32 y releva 10 min antes',
   mo.abrir === Date.parse('2026-12-09T13:50:00Z') && mo.fin === Date.parse('2026-12-09T16:32:00Z') &&
   mo.relevoEn === Date.parse('2026-12-09T16:22:00Z'));
ok('el relevo queda dentro de la ventana y traslapa (la siguiente sostiene más allá del fin)',
   minutosDeVentana(new Date(mo.relevoEn)) > 0 && planear(new Date(mo.relevoEn)).sostener * 60000 + mo.relevoEn > mo.fin);
ok('el día de México empieza a las 06:00Z', inicioDiaMexico(D('2026-12-09T05:59:00Z')) === '2026-12-08T06:00:00Z' &&
   inicioDiaMexico(D('2026-12-09T06:00:00Z')) === '2026-12-09T06:00:00Z');

// -- who yields ---------------------------------------------------------------
const t0 = Date.parse('2026-12-09T14:00:00Z'), min = 60000;
ok('sola: no cede', !cedeTurno([{ id: 9, inicio: t0 }], 9, t0));
ok('otra más vieja con 300 min por delante: cede', cedeTurno([{ id: 5, inicio: t0 - 40 * min }, { id: 9, inicio: t0 }], 9, t0));
ok('la vieja en sus últimos 10 min (yo soy el relevo): no cede',
   !cedeTurno([{ id: 5, inicio: t0 - 330 * min }, { id: 9, inicio: t0 }], 9, t0));
ok('otra más nueva: no cede', !cedeTurno([{ id: 12, inicio: t0 + min }, { id: 9, inicio: t0 }], 9, t0 + min));
ok('mismo arranque: cede la de id mayor, y solo ella',
   cedeTurno([{ id: 5, inicio: t0 }, { id: 9, inicio: t0 }], 9, t0) &&
   !cedeTurno([{ id: 5, inicio: t0 }, { id: 9, inicio: t0 }], 5, t0));

// -- the relay decision -------------------------------------------------------
const rel = (iso, finIso, n) => decidirRelevo({ ahora: D(iso), fin: D(finIso), despachosHoy: n });
ok('a media ventana con 0 hoy: relevo', rel('2026-12-09T19:30:00Z', '2026-12-09T19:40:00Z', 0) === 'relevo');
ok('con TOPE_RELEVOS hoy: tope', rel('2026-12-09T19:30:00Z', '2026-12-09T19:40:00Z', TOPE_RELEVOS) === 'tope');
ok('con más del tope: tope', rel('2026-12-09T19:30:00Z', '2026-12-09T19:40:00Z', 9) === 'tope');
ok('sin conteo: no despacha', rel('2026-12-09T19:30:00Z', '2026-12-09T19:40:00Z', null) === 'sin_conteo');
ok('después de las 20:00: fuera, aun con 0', rel('2026-12-10T02:10:00Z', '2026-12-10T02:20:00Z', 0) === 'fuera');
ok('antes de las 7:50: fuera', rel('2026-12-09T13:40:00Z', '2026-12-09T13:50:00Z', 0) === 'fuera');
ok('a 12 min de las 20:00: fuera', rel('2026-12-10T01:48:00Z', '2026-12-10T01:58:00Z', 0) === 'fuera');
ok('sábado: fuera', rel('2026-12-12T18:00:00Z', '2026-12-12T18:10:00Z', 0) === 'fuera');
ok('si ya sostiene hasta las 20:00: innecesario', rel('2026-12-09T23:00:00Z', '2026-12-10T02:00:00Z', 0) === 'innecesario');

// -- a fake GitHub API --------------------------------------------------------
function falsa({ conteos = [0], enCurso = [], fallaPost = 0, fallaConteo = false } = {}) {
  const api = { posts: 0, lecturas: 0, i: 0 };
  api.enCurso = async () => enCurso;
  api.despachosDesde = async () => {
    api.lecturas++;
    const c = conteos[Math.min(api.i++, conteos.length - 1)];
    if (fallaConteo || c === 'falla') throw new Error('x');
    return c;
  };
  api.despachar = async () => { api.posts++; if (api.posts <= fallaPost) throw new Error('x'); };
  return api;
}
const a = D('2026-12-09T19:30:00Z'), finA = D('2026-12-09T19:40:00Z');
const sinPausa = async () => {};
const corre = (api, opc = {}) => intentarRelevo({ api, reloj: () => opc.ahora || a, fin: opc.fin || finA, ref: 'master', pausa: sinPausa });

let f = falsa({ conteos: [1] }), r = await corre(f);
ok('relevo normal: 1 POST, evento=relevo n=2', f.posts === 1 && r.evento === 'relevo' && r.n === 2);
f = falsa({ conteos: [TOPE_RELEVOS] }); r = await corre(f);
ok('en el tope: 0 POST, evento=tope', f.posts === 0 && r.evento === 'tope' && r.n === TOPE_RELEVOS);
f = falsa({ fallaConteo: true }); r = await corre(f);
ok('sin poder contar: 0 POST, evento=relevo_fallido', f.posts === 0 && r.evento === 'relevo_fallido');
f = falsa({ conteos: [0] }); r = await corre(f, { ahora: D('2026-12-10T02:05:00Z'), fin: D('2026-12-10T02:15:00Z') });
ok('fuera de la ventana: 0 POST y nada que imprimir', f.posts === 0 && r.evento === null);
f = falsa({ conteos: [0, 0, 0], fallaPost: 9 }); r = await corre(f);
ok('POST que falla siempre: 3 intentos y relevo_fallido', f.posts === 3 && r.evento === 'relevo_fallido');
f = falsa({ conteos: [0, 0], fallaPost: 1 }); r = await corre(f);
ok('POST que falla una vez: 2 intentos y relevo', f.posts === 2 && r.evento === 'relevo');
f = falsa({ conteos: [0, 1], fallaPost: 1 }); r = await corre(f);
ok('POST que "falló" pero llegó a GitHub: no repite', f.posts === 1 && r.evento === 'relevo' && r.n === 1);
f = falsa({ conteos: [TOPE_RELEVOS - 1, TOPE_RELEVOS], fallaPost: 1 }); r = await corre(f);
ok('el reintento vuelve a mirar el tope', f.posts === 1 && r.evento !== 'relevo_fallido' && r.n === TOPE_RELEVOS);
f = falsa({ conteos: [0, 'falla'], fallaPost: 9 }); r = await corre(f);
ok('reintento sin poder recontar: no vuelve a despachar', f.posts === 1 && r.evento === 'relevo_fallido');
f = falsa({ conteos: [0, 0], fallaPost: 9 });
let reloj = [D('2026-12-10T01:30:00Z'), D('2026-12-10T01:30:00Z'), D('2026-12-10T01:52:00Z')];
r = await intentarRelevo({ api: f, reloj: () => reloj.length > 1 ? reloj.shift() : reloj[0], fin: D('2026-12-10T01:40:00Z'), ref: 'master', pausa: sinPausa });
ok('reintento cuando ya cerró la ventana: no vuelve a despachar', f.posts === 1 && r.evento === 'relevo_fallido');
const muchos = [];
for (let k = 0; k < 20; k++) { const g = falsa({ conteos: [k] }); await corre(g); muchos.push(g.posts); }
ok('20 corridas seguidas el mismo día: solo TOPE_RELEVOS despachan',
   muchos.reduce((s, x) => s + x, 0) === TOPE_RELEVOS);

// -- the start check ----------------------------------------------------------
const ahoraI = D('2026-12-09T15:00:00Z'), tI = ahoraI.getTime();
r = await revisarInicio({ api: null, ahora: ahoraI, miId: 9, disparo: 'schedule' });
ok('sin API: sigue', r.evento === 'sigue');
r = await revisarInicio({ api: falsa({ enCurso: [{ id: 5, inicio: tI - 60 * min }, { id: 9, inicio: tI }] }), ahora: ahoraI, miId: 9, disparo: 'schedule' });
ok('cron con otra vigente: duplicado', r.evento === 'duplicado');
r = await revisarInicio({ api: falsa({ conteos: [TOPE_RELEVOS + 1] }), ahora: ahoraI, miId: 9, disparo: 'workflow_dispatch' });
ok('despachada en un día pasado del tope: tope al arrancar', r.evento === 'tope');
r = await revisarInicio({ api: falsa({ conteos: [TOPE_RELEVOS] }), ahora: ahoraI, miId: 9, disparo: 'workflow_dispatch' });
ok('despachada justo en el tope (es la 4.ª): sigue', r.evento === 'sigue');
r = await revisarInicio({ api: falsa({ conteos: [TOPE_RELEVOS + 3] }), ahora: ahoraI, miId: 9, disparo: 'schedule' });
ok('un cron no se para por el tope (sostener no despacha nada)', r.evento === 'sigue');

// -- crearApi -----------------------------------------------------------------
ok('sin token: sin API', crearApi({ GITHUB_REPOSITORY: 'a/b' }) === null);
ok('repositorio raro: sin API', crearApi({ VIGILANTE_TOKEN: 't', GITHUB_REPOSITORY: 'a/b c' }) === null);
const vistos = [];
const fetchFalso = async (u, o) => {
  vistos.push({ u, metodo: (o && o.method) || 'GET', auth: o.headers.Authorization });
  if (u.endsWith('/dispatches')) return { ok: true, status: 204, json: async () => ({}) };
  if (u.includes('event=workflow_dispatch')) return { ok: true, json: async () => ({ total_count: 2 }) };
  return { ok: true, json: async () => ({ workflow_runs: [{ id: 7, run_started_at: '2026-12-09T14:00:00Z' }] }) };
};
const api = crearApi({ VIGILANTE_TOKEN: 'tok', GITHUB_REPOSITORY: 'a/b' }, fetchFalso);
const nHoy = await api.despachosDesde('2026-12-09T06:00:00Z');
const enC = await api.enCurso();
await api.despachar('master');
ok('cuenta los workflow_dispatch desde las 00:00 MX', nHoy === 2 &&
   vistos[0].u.endsWith('/actions/workflows/vigilante.yml/runs?event=workflow_dispatch&per_page=1&created=%3E%3D2026-12-09T06%3A00%3A00Z'));
ok('lee las corridas en curso', enC.length === 1 && enC[0].id === 7 && enC[0].inicio === Date.parse('2026-12-09T14:00:00Z'));
ok('despacha con POST a /dispatches y el token en el encabezado',
   vistos[2].metodo === 'POST' && vistos[2].u.endsWith('/vigilante.yml/dispatches') && vistos[2].auth === 'Bearer tok' &&
   vistos.every(x => !x.u.includes('tok')));
const apiMal = crearApi({ VIGILANTE_TOKEN: 'tok', GITHUB_REPOSITORY: 'a/b' }, async () => ({ ok: false, status: 403 }));
let lanzo = null;
try { await apiMal.despachar('master'); } catch (e) { lanzo = e.message; }
ok('un error de la API no trae el texto de la respuesta', lanzo === 'api');

console.log(`\n=== results: ${pass} passed, ${fail} failed ===`);
process.exit(fail ? 1 : 0);
