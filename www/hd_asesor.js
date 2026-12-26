/* www/hd_asesor.js -- the advisor panel's own moves (R/asesor_module.R).
 *
 * Opening, hiding and closing are the shared side panel's (www/panel_lateral.js).
 * Here, in the browser at once, before any trip to the server:
 *   - enviar: the question goes as {texto, n} in input «enviar_txt»; the
 *     user's bubble and the "thinking" line appear right away (the server
 *     draws both again when it answers);
 *   - Enter sends, Shift+Enter breaks the line;
 *   - sugerencia: of the suggestions the server listed (data-hd-sugerencias),
 *     shows the one after the last this browser showed (its id in
 *     localStorage «hdAsesorSugerencia»), so it changes every session; within
 *     one page it stays the same. sugerir sends it like a typed question.
 * `ns` is the module's prefix (ns("") in R), e.g. "ase-". No text of its
 * own: the "thinking" line is a hidden template the server drew with tr().
 */
(function () {
  if (window.hdAsesor) return;

  function el(ns, id) { return document.getElementById(ns + id); }

  var CLAVE = 'hdAsesorSugerencia', elegida = {};
  function guardada() { try { return window.localStorage.getItem(CLAVE); } catch (e) { return null; } }
  function guardar(id) { try { window.localStorage.setItem(CLAVE, id); } catch (e) { /* private mode */ } }

  var A = window.hdAsesor = {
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
    },

    /* Called by the panel's own script each time the server draws it. */
    sugerencia: function (ns) {
      var c = el(ns, 'sugerencia'), b = el(ns, 'sugerencia_txt');
      if (!c || !b) return false;
      var lista;
      try { lista = JSON.parse(c.getAttribute('data-hd-sugerencias') || '[]'); } catch (e) { lista = []; }
      if (!lista.length) return false;
      var pos = function (id) { for (var i = 0; i < lista.length; i++) if (lista[i].id === id) return i; return -1; };
      var i = pos(elegida[ns]);
      if (i < 0) {
        i = (pos(guardada()) + 1) % lista.length;   /* -1 (none, or no longer listed) starts at 0 */
        elegida[ns] = lista[i].id;
        guardar(lista[i].id);
      }
      b.textContent = lista[i].texto;
      b.setAttribute('data-id', lista[i].id);
      return false;
    },

    sugerir: function (ns) {
      var t = el(ns, 'pregunta'), b = el(ns, 'sugerencia_txt');
      if (!t || !b || !el(ns, 'enviar')) return false;
      t.value = b.textContent;
      return A.enviar(ns);
    }
  };

  document.addEventListener('keydown', function (e) {
    var t = e.target;
    if (!t || t.tagName !== 'TEXTAREA' || e.key !== 'Enter' || e.shiftKey || e.isComposing) return;
    /* the advisor's own field: «<ns>pregunta» inside the panel «<ns>caja» */
    if (!/pregunta$/.test(t.id || '')) return;
    var ns = t.id.slice(0, -'pregunta'.length);
    var caja = t.closest ? t.closest('.hd-panel') : null;
    if (!caja || caja.id !== ns + 'caja') return;
    e.preventDefault();
    A.enviar(ns);
  });
})();
