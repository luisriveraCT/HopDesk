/* www/hd_asesor.js -- the advisor panel's own moves (R/asesor_module.R).
 *
 * Everything here happens in the browser at once, before any trip to the
 * server:
 *   - abrir / ocultar / alternar: the panel, and the small «Asesor» button
 *     it leaves when hidden;
 *   - enviar: the question goes as {texto, n} in input «enviar_txt»; the
 *     user's bubble and the "thinking" line appear right away (the server
 *     draws both again when it answers);
 *   - Enter sends, Shift+Enter breaks the line.
 * `ns` is the module's prefix (ns("") in R), e.g. "ase-". No text of its
 * own: the "thinking" line is a hidden template the server drew with tr().
 */
(function () {
  if (window.hdAsesor) return;

  function el(ns, id) { return document.getElementById(ns + id); }

  var A = window.hdAsesor = {
    abierto: function (ns) {
      var c = el(ns, 'caja');
      return !!(c && c.classList.contains('abierto'));
    },
    abrir: function (ns) {
      var c = el(ns, 'caja'), m = el(ns, 'mini_btn');
      if (c) c.classList.add('abierto');
      if (m) m.classList.remove('visible');
      var t = el(ns, 'pregunta');
      if (t) setTimeout(function () { t.focus(); }, 0);
      return false;
    },
    ocultar: function (ns) {
      var c = el(ns, 'caja'), m = el(ns, 'mini_btn');
      if (c) c.classList.remove('abierto');
      if (m) m.classList.add('visible');
      return false;
    },
    alternar: function (ns) {
      return A.abierto(ns) ? A.ocultar(ns) : A.abrir(ns);
    },
    /* Only when the footer shows the send button (the advisor is ready). */
    enviar: function (ns) {
      var t = el(ns, 'pregunta'), pie = el(ns, 'pie_estado'), plantilla = el(ns, 'pensando_plantilla');
      if (!t || !el(ns, 'enviar') || !window.Shiny) return false;
      var texto = (t.value || '').trim();
      if (!texto) return false;
      var caja = el(ns, 'mensajes');
      if (caja) {
        var b = document.createElement('div');
        b.className = 'hd-asesor-msj usuario';
        b.textContent = texto;
        caja.appendChild(b);
        var lista = caja.closest('.hd-asesor-msjs');
        if (lista) lista.scrollTop = lista.scrollHeight;
      }
      if (pie && plantilla) pie.innerHTML = plantilla.innerHTML;
      A.n = (A.n || 0) + 1;
      Shiny.setInputValue(ns + 'enviar_txt', { texto: texto, n: A.n }, { priority: 'event' });
      return false;
    }
  };

  document.addEventListener('keydown', function (e) {
    var t = e.target;
    if (!t || t.tagName !== 'TEXTAREA' || e.key !== 'Enter' || e.shiftKey || e.isComposing) return;
    var caja = t.closest ? t.closest('.hd-asesor-caja') : null;
    if (!caja) return;
    var ns = caja.getAttribute('data-ns') || '';
    if (t.id !== ns + 'pregunta') return;
    e.preventDefault();
    A.enviar(ns);
  });
})();
