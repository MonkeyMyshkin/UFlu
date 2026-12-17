// SPDX-License-Identifier: GPL-3.0-or-later
// Browser-side helpers for the UFlu student app (runs inside Shinylive's
// iframe). Gets the class join from the loading screen on the top-level page,
// registers the nickname with the relay, sends finished games (with retries
// and a copy kept until the relay acknowledges it), and keyboard shortcuts.
(function () {
  const PENDING_KEY = "uflu_pending_v1";

  function topWin() { try { void window.top.location.href; return window.top; } catch (e) { return window; } }
  function clientId() {
    try {
      let id = localStorage.getItem("uflu_client_id");
      if (!id) {
        id = crypto.randomUUID ? crypto.randomUUID() : String(Math.random()).slice(2) + String(Date.now());
        localStorage.setItem("uflu_client_id", id);
      }
      return id;
    } catch (e) { return "anon-" + String(Math.random()).slice(2); }
  }
  function storedNick(session) {
    try { return session ? (localStorage.getItem("uflu_nick_" + session) || "") : ""; } catch (e) { return ""; }
  }
  function pendingAll() { try { return JSON.parse(localStorage.getItem(PENDING_KEY) || "{}"); } catch (e) { return {}; } }
  function pendingSet(all) { try { localStorage.setItem(PENDING_KEY, JSON.stringify(all)); } catch (e) {} }
  const sleep = ms => new Promise(res => setTimeout(res, ms));

  async function post(url, body, tries) {
    let last = { ok: false, error: "not sent" };
    for (let attempt = 0; attempt < tries; attempt++) {
      try {
        const r = await fetch(url, { method: "POST", headers: { "Content-Type": "text/plain" }, body: body });
        let j = {};
        try { j = await r.json(); } catch (e) {}
        if (r.ok) return Object.assign({ ok: true }, j);
        last = { ok: false, status: r.status, error: j.error || ("HTTP " + r.status) };
        if (r.status < 500 && r.status !== 429) return last;     // won't get better by retrying
      } catch (e) { last = { ok: false, error: "network: " + e.message }; }
      if (attempt < tries - 1) await sleep(1000 * Math.pow(2, attempt));
    }
    return last;
  }

  // Games that could not be sent earlier (e.g. the connection dropped)
  async function resendPending() {
    const all = pendingAll();
    for (const key of Object.keys(all)) {
      const p = all[key];
      if (Date.now() - (p.at || 0) > 7 * 864e5) { delete all[key]; continue; }   // the relay keeps 7 days
      const r = await post(p.url, p.body, 1);
      if (r.ok || (r.status && r.status < 500)) delete all[key];
    }
    pendingSet(all);
  }

  let started = false;
  $(document).on("shiny:connected", function () {
    const T = topWin();
    const meta = {
      load_ms: Math.round(Date.now() - ((T.UFLU && T.UFLU.loadStart) || performance.timeOrigin)),
      width: T.innerWidth || window.innerWidth
    };
    Shiny.setInputValue("client_meta", meta);
    const send = join => Shiny.setInputValue("join", Object.assign({ nickname: storedNick(join.session) }, join));
    if (T.UFLU) {
      T.UFLU.onJoin(send);
    } else {
      // Running without the loading screen (e.g. shiny::runApp during development)
      const p = new URLSearchParams(window.location.search);
      const code = (p.get("session") || "").toUpperCase();
      send(code ? { mode: "class", session: code, scenario: "", route: "dev" }
                : { mode: "practice", session: "", scenario: "", route: "dev" });
    }
    resendPending();
  });
  // One week per press: a double tap mustn't skip a week
  $(document).on("click", "#advance", function () { const b = this; setTimeout(() => { b.disabled = true; }, 0); });
  $(document).on("shiny:idle", function () {
    $("#advance").prop("disabled", false);
    if (started) return;
    started = true;
    const T = topWin();
    if (T.UFLU) T.UFLU.appReady();
  });

  $(function () {
    Shiny.addCustomMessageHandler("uflu_hello", async function (m) {
      const r = await post(m.relay + "/s/" + m.session + "/hello",
                           JSON.stringify({ client_id: clientId(), nickname: m.nickname }), 3);
      if (r.ok && r.nickname) { try { localStorage.setItem("uflu_nick_" + m.session, r.nickname); } catch (e) {} }
      Shiny.setInputValue("hello_result", Object.assign({ nonce: Date.now(), asked: m.nickname }, r));
    });

    Shiny.addCustomMessageHandler("uflu_post", async function (m) {
      const all = pendingAll();
      all[m.key] = { url: m.url, body: m.body, at: Date.now() };
      pendingSet(all);
      const r = await post(m.url, m.body, 5);
      if (r.ok || (r.status && r.status < 500 && r.status !== 429)) {
        const now = pendingAll(); delete now[m.key]; pendingSet(now);
      }
      Shiny.setInputValue("post_result", Object.assign({ key: m.key, nonce: Date.now() }, r));
    });

    Shiny.addCustomMessageHandler("uflu_copy", function (m) {
      const el = document.getElementById(m.id);
      if (!el) return;
      const text = el.value || el.textContent;
      const done = () => Shiny.setInputValue("copied", { id: m.id, nonce: Date.now() });
      if (navigator.clipboard) navigator.clipboard.writeText(text).then(done, () => { el.select(); document.execCommand("copy"); done(); });
      else { el.select(); document.execCommand("copy"); done(); }
    });

    Shiny.addCustomMessageHandler("uflu_scroll_top", function (m) { window.scrollTo(0, 0); try { topWin().scrollTo(0, 0); } catch (e) {} });

    // Enter advances the week (unless typing, on a button, or a pop-up is open)
    document.addEventListener("keydown", function (ev) {
      if (ev.key !== "Enter" || ev.repeat) return;
      const t = ev.target;
      if (t && (t.tagName === "INPUT" && t.type !== "checkbox" || t.tagName === "TEXTAREA" || t.tagName === "BUTTON" || t.tagName === "A")) return;
      if (document.querySelector(".modal.show")) return;
      const btn = document.getElementById("advance");
      if (btn && btn.offsetParent !== null && !btn.disabled) { ev.preventDefault(); btn.click(); }
    });
  });
})();
