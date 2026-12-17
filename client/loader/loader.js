// SPDX-License-Identifier: GPL-3.0-or-later
// UFlu loading screen (top-level page). Joins a class while webR loads, then
// hands the result to the app, which runs in Shinylive's iframe on the same
// origin and calls window.UFLU.appReady() / window.UFLU.onJoin(cb).
(function () {
  const U = window.UFLU = {
    relay: "__UFLU_RELAY_URL__", join: null, ready: false, callbacks: [],
    onJoin(cb) { if (U.join) cb(U.join); else U.callbacks.push(cb); },
    appReady() { U.ready = true; update(); },
    loadStart: Date.now()
  };
  const CODE_RE = /^[A-HJKMNP-Z2-9]{6}$/;
  const $ = id => document.getElementById(id);
  const show = (id, on) => { $(id).hidden = !on; };

  function update() {
    if (U.ready) {
      document.querySelector("#uflu-loader").classList.add("uflu-l-ready");
      $("uflu-l-status").textContent = U.join ? "Starting\u2026" : "Ready. Join your class to start.";
      $("uflu-l-hint").hidden = true;
    }
    if (U.join && U.ready) {
      const el = $("uflu-loader");
      el.classList.add("uflu-l-done");
      setTimeout(() => el.remove(), 500);
    }
  }
  function decide(join) {
    U.join = join;
    show("uflu-l-form", false); show("uflu-l-checking", false);
    if (join.mode === "class") { $("uflu-l-code-shown").textContent = join.session; show("uflu-l-joined", true); }
    else show("uflu-l-practice", true);
    U.callbacks.splice(0).forEach(cb => cb(join));
    update();
  }
  // Shinylive reloads the page once on a first visit (when its service worker
  // takes control), so a typed code is kept in the URL and in sessionStorage.
  function setUrl(code) {
    const q = code ? "?session=" + code + "&via=code" : "";
    try { history.replaceState(null, "", location.pathname + q + location.hash); } catch (e) {}
  }
  function fail(msg, code) {
    setUrl("");
    show("uflu-l-checking", false); show("uflu-l-form", true);
    if (code) $("uflu-l-code").value = code;
    $("uflu-l-msg").textContent = msg;
    $("uflu-l-code").focus();
  }
  async function lookup(code, route) {
    show("uflu-l-form", false); show("uflu-l-checking", true);
    for (let attempt = 0; attempt < 3; attempt++) {
      try {
        const r = await fetch(U.relay + "/s/" + code, { cache: "no-store" });
        if (r.ok) {
          const j = await r.json();
          return decide({ mode: "class", session: code, scenario: j.scenario || "", route: route });
        }
        if (r.status === 404) return fail("No open class has the code " + code + ". Check it with your instructor.", code);
        if (r.status < 500) return fail("That code isn't valid. Check it with your instructor.", code);
      } catch (e) { /* network: retry */ }
      await new Promise(res => setTimeout(res, 1500));
    }
    fail("Couldn't reach the class server. Check your connection and try again, or play without a class.", code);
  }
  function normalise(s) { return String(s || "").toUpperCase().replace(/[^A-Z0-9]/g, ""); }

  $("uflu-l-form").addEventListener("submit", ev => {
    ev.preventDefault();
    const code = normalise($("uflu-l-code").value);
    if (!CODE_RE.test(code)) {
      return fail(code.length !== 6
        ? "Class codes have 6 characters."
        : "Class codes use the letters A\u2013Z except I, L and O, and the digits 2\u20139.");
    }
    $("uflu-l-msg").textContent = "";
    setUrl(code);
    lookup(code, "code");
  });
  $("uflu-l-code").addEventListener("input", ev => {
    try { sessionStorage.setItem("uflu_l_draft", ev.target.value); } catch (e) {}
  });
  $("uflu-l-skip").addEventListener("click", () => decide({ mode: "practice", session: "", scenario: "", route: "practice" }));

  const secs = setInterval(() => {
    if (U.ready) return clearInterval(secs);
    const s = Math.round((Date.now() - U.loadStart) / 1000);
    $("uflu-l-secs").textContent = s >= 3 ? "(" + s + " s)" : "";
    if (s === 90) $("uflu-l-hint").textContent = "Still loading. On a slow connection this can take a few minutes; reload the page if nothing happens.";
  }, 1000);

  const params = new URLSearchParams(window.location.search);
  const code = normalise(params.get("session") || params.get("code"));
  if (code) {
    const via = params.get("via");
    if (CODE_RE.test(code)) lookup(code, via === "qr" || via === "code" ? via : "link");
    else fail("The link's class code isn't valid. Type the code your instructor gave you.", code);
  } else {
    let draft = "";
    try { draft = sessionStorage.getItem("uflu_l_draft") || ""; } catch (e) {}
    if (draft) $("uflu-l-code").value = draft;
    show("uflu-l-form", true);
  }
})();
