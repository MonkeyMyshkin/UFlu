// SPDX-License-Identifier: GPL-3.0-or-later
// Browser-side helpers for the UFlu client: read join parameters from the
// top-level page (Shinylive runs the app in an iframe), check class codes
// with the relay Worker, and POST results to it.
(function () {
  function topLocation() {
    try { return window.top.location; } catch (e) { return window.location; }
  }
  function clientId() {
    try {
      let id = localStorage.getItem("uflu_client_id");
      if (!id) { id = (crypto.randomUUID ? crypto.randomUUID() : String(Math.random()).slice(2)); localStorage.setItem("uflu_client_id", id); }
      return id;
    } catch (e) { return "anon-" + String(Math.random()).slice(2); }
  }
  function loadMs() {
    try {
      const nav = window.top.performance.getEntriesByType("navigation")[0];
      return Math.round(window.top.performance.now() - (nav ? nav.startTime : 0));
    } catch (e) { return Math.round(performance.now()); }
  }

  $(document).on("shiny:connected", function () {
    const loc = topLocation();
    const p = new URLSearchParams(loc.search || window.location.search);
    Shiny.setInputValue("url_params", {
      session: p.get("session") || "", scenario: p.get("scenario") || ""
    });
    Shiny.setInputValue("client_meta", { load_ms: loadMs(), ua: navigator.userAgent, href: loc.href });
  });

  $(function () {
    Shiny.addCustomMessageHandler("uflu_lookup", async function (m) {
      const nonce = Date.now();
      for (let attempt = 0; attempt < 3; attempt++) {
        try {
          const r = await fetch(m.relay + "/s/" + encodeURIComponent(m.code), { cache: "no-store" });
          const j = await r.json();
          if (r.ok) { Shiny.setInputValue("lookup_result", Object.assign({ ok: true, code: m.code, nonce }, j)); return; }
          if (r.status < 500 || attempt === 2) {
            Shiny.setInputValue("lookup_result", { ok: false, status: r.status, error: j.error || "code not found", nonce }); return;
          }
        } catch (e) {
          if (attempt === 2) { Shiny.setInputValue("lookup_result", { ok: false, error: String(e), nonce }); return; }
        }
        await new Promise(res => setTimeout(res, 2000));
      }
    });

    Shiny.addCustomMessageHandler("uflu_hello", function (m) {
      fetch(m.relay + "/s/" + m.session + "/hello", {
        method: "POST", headers: { "Content-Type": "text/plain" },
        body: JSON.stringify({ client_id: clientId() })
      }).catch(function () {});
    });

    Shiny.addCustomMessageHandler("uflu_post", async function (m) {
      const nonce = Date.now();
      try { localStorage.setItem("uflu_pending", m.body); } catch (e) {}
      let last = null;
      for (let attempt = 0; attempt < 4; attempt++) {
        try {
          const r = await fetch(m.url, { method: "POST", headers: { "Content-Type": "text/plain" }, body: m.body });
          const j = await r.json();
          if (r.ok) {
            try { localStorage.removeItem("uflu_pending"); } catch (e) {}
            Shiny.setInputValue("post_result", Object.assign({ ok: true, nonce }, j)); return;
          }
          last = { ok: false, status: r.status, error: j.error, nonce };
          if (r.status < 500) break;
        } catch (e) { last = { ok: false, error: String(e), nonce }; }
        await new Promise(res => setTimeout(res, 1000 * Math.pow(2, attempt)));
      }
      Shiny.setInputValue("post_result", last);
    });
  });
})();
