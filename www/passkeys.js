/* =============================================================================
 * www/passkeys.js — Entrar con huella o Face ID (passkeys, WebAuthn)
 * The server side is R/passkeys.R (checks) and R/passkeys_modulo.R (☰).
 *
 *  - Sign-in page: the button #hd-passkey-entrar (drawn only when the feature
 *    is on) shows itself only when this browser can do passkeys. A click asks
 *    ./?passkey_reto=entrar for the get() options, lets the device ask for
 *    the fingerprint, Face ID or PIN, and goes to ./?passkey=<answer>; the
 *    server answers 302 to the app (or to ./?passkey_no=1, which shows
 *    #hd-passkey-error). A cancelled prompt does nothing.
 *  - Inside the app: the messages hdPasskeyCrear (register, after the
 *    password) and hdPasskeyFirmar (unlock Permisos) run create()/get() and
 *    answer with Shiny.setInputValue(<input>, answer | {error: name}).
 *  - Everything travels base64url; the answer is never written to the browser's log.
 *  - No timers on the sign-in page (PERF14): one short wait for Shiny only.
 * ============================================================================= */
(function () {
  'use strict';
  function aB64u(buf) {
    var b = new Uint8Array(buf), s = '';
    for (var i = 0; i < b.length; i++) s += String.fromCharCode(b[i]);
    return btoa(s).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
  }
  function deB64u(s) {
    s = String(s || '').replace(/-/g, '+').replace(/_/g, '/');
    while (s.length % 4) s += '=';
    var b = atob(s), u = new Uint8Array(b.length);
    for (var i = 0; i < b.length; i++) u[i] = b.charCodeAt(i);
    return u.buffer;
  }
  function textoB64u(t) { return aB64u(new TextEncoder().encode(t)); }
  function credenciales(lista) {
    return (lista || []).map(function (c) { return { type: 'public-key', id: deB64u(c.id) }; });
  }

  /* What a passkey needs here: WebAuthn, and the SPKI key at registration
     (getPublicKey: Chrome/Edge 85+, Safari 16+, Firefox 119+). */
  function soporta() {
    return !!(window.PublicKeyCredential && navigator.credentials && navigator.credentials.get &&
              window.AuthenticatorAttestationResponse &&
              typeof AuthenticatorAttestationResponse.prototype.getPublicKey === 'function' &&
              typeof AuthenticatorAttestationResponse.prototype.getAuthenticatorData === 'function' &&
              window.TextEncoder);
  }

  /* A short name for this device, when the person leaves it blank. */
  function nombreDispositivo() {
    var ua = navigator.userAgent || '';
    var so = /iPhone/.test(ua) ? 'iPhone' : /iPad/.test(ua) ? 'iPad' : /Android/.test(ua) ? 'Android' :
             /Windows/.test(ua) ? 'Windows' : /Mac OS X/.test(ua) ? 'Mac' : /Linux/.test(ua) ? 'Linux' : '';
    var nav = /Edg\//.test(ua) ? 'Edge' : /Firefox\//.test(ua) ? 'Firefox' : /Chrome\//.test(ua) ? 'Chrome' :
              /Safari\//.test(ua) ? 'Safari' : '';
    return [so, nav].filter(Boolean).join(' · ');
  }

  function opcionesFirma(o) {
    return { challenge: deB64u(o.challenge), rpId: o.rpId, userVerification: o.userVerification || 'required',
             timeout: o.timeout, allowCredentials: credenciales(o.allowCredentials) };
  }
  function respuestaFirma(c) {
    var r = c.response;
    return { id: aB64u(c.rawId), cdj: aB64u(r.clientDataJSON), ad: aB64u(r.authenticatorData),
             firma: aB64u(r.signature), uh: r.userHandle ? aB64u(r.userHandle) : '' };
  }

  /* ── The sign-in page ─────────────────────────────────────────────────── */
  function mostrarError() {
    var e = document.getElementById('hd-passkey-error');
    if (e) e.style.display = '';
  }
  function entrar(btn) {
    if (btn.disabled) return;
    btn.disabled = true;
    fetch('./?passkey_reto=entrar', { credentials: 'same-origin', cache: 'no-store' })
      .then(function (r) { if (r.status !== 200) throw new Error('reto'); return r.json(); })
      .then(function (o) { return navigator.credentials.get({ publicKey: opcionesFirma(o) }); })
      .then(function (c) {
        window.location.href = './?passkey=' + textoB64u(JSON.stringify(respuestaFirma(c)));
      })
      .catch(function (e) {
        btn.disabled = false;
        if (e && (e.name === 'NotAllowedError' || e.name === 'AbortError')) return;   // cancelled
        mostrarError();
      });
  }
  function prepararEntrada() {
    if (soporta()) {
      document.documentElement.classList.add('hd-passkey-si');
      var b = document.getElementById('hd-passkey-entrar');
      if (b) {
        b.style.display = '';
        b.addEventListener('click', function (ev) { ev.preventDefault(); entrar(b); });
      }
    }
    if (/[?&]passkey_no=1(&|$)/.test(window.location.search)) mostrarError();
  }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', prepararEntrada);
  else prepararEntrada();

  /* ── Inside the app ───────────────────────────────────────────────────── */
  function responder(input, valor) {
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(input, valor, { priority: 'event' });
  }
  function crear(m) {
    if (!soporta()) { responder(m.input, { error: 'NotSupportedError' }); return; }
    var o = m.opciones;
    var pk = { challenge: deB64u(o.challenge), rp: o.rp,
               user: { id: deB64u(o.user.id), name: o.user.name, displayName: o.user.displayName },
               pubKeyCredParams: o.pubKeyCredParams, authenticatorSelection: o.authenticatorSelection,
               attestation: o.attestation || 'none', timeout: o.timeout,
               excludeCredentials: credenciales(o.excludeCredentials) };
    navigator.credentials.create({ publicKey: pk }).then(function (c) {
      var r = c.response;
      responder(m.input, { id: aB64u(c.rawId), cdj: aB64u(r.clientDataJSON), ad: aB64u(r.getAuthenticatorData()),
                           spki: aB64u(r.getPublicKey()), alg: r.getPublicKeyAlgorithm(),
                           dispositivo: (m.dispositivo || '').trim() || nombreDispositivo() });
    }).catch(function (e) { responder(m.input, { error: (e && e.name) || 'Error' }); });
  }
  function firmar(m) {
    if (!soporta()) { responder(m.input, { error: 'NotSupportedError' }); return; }
    navigator.credentials.get({ publicKey: opcionesFirma(m.opciones) })
      .then(function (c) { responder(m.input, respuestaFirma(c)); })
      .catch(function (e) { responder(m.input, { error: (e && e.name) || 'Error' }); });
  }
  (function registrar(n) {
    if (window.Shiny && Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('hdPasskeyCrear', crear);
      Shiny.addCustomMessageHandler('hdPasskeyFirmar', firmar);
    } else if (n < 250) setTimeout(function () { registrar(n + 1); }, 20);
  })(0);
})();
