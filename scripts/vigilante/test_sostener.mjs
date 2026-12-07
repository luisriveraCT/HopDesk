// node scripts/vigilante/test_sostener.mjs  -- the office-hours window of
// sostener.mjs, with fixed instants (Mexico = UTC-6, no daylight saving).
// Also run by tests/test_vigilante.R.
import { minutosRestantes, horaMexico } from './sostener.mjs';

let pass = 0, fail = 0;
const ok = (label, cond) => { if (cond) { pass++; console.log(' PASS:', label); } else { fail++; console.log(' FAIL:', label); } };
const m = iso => minutosRestantes(new Date(iso));

ok('lunes 8:00 MX -> 340 (tope de un job)', m('2026-12-07T14:00:00Z') === 340);
ok('lunes 7:49 MX -> 0 (antes de abrir)', m('2026-12-07T13:49:00Z') === 0);
ok('lunes 7:50 MX -> 340', m('2026-12-07T13:50:00Z') === 340);
ok('viernes 17:00 MX -> 180 (hasta las 20:00)', m('2026-12-11T23:00:00Z') === 180);
ok('lunes 19:30 MX (martes 1:30 UTC) -> 30', m('2026-12-08T01:30:00Z') === 30);
ok('lunes 20:00 MX -> 0', m('2026-12-08T02:00:00Z') === 0);
ok('sábado 12:00 MX -> 0', m('2026-12-12T18:00:00Z') === 0);
ok('domingo 12:00 MX -> 0', m('2026-12-13T18:00:00Z') === 0);
ok('viernes 23:00 MX (sábado UTC) -> 0', m('2026-12-12T05:00:00Z') === 0);
ok('medianoche en formato 0-23, no 24', horaMexico(new Date('2026-12-08T06:00:00Z')).minutos === 0);

console.log(`\n=== results: ${pass} passed, ${fail} failed ===`);
process.exit(fail ? 1 : 0);
