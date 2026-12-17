// SPDX-License-Identifier: GPL-3.0-or-later
// UFlu relay Worker. A fixed HTTPS address that students' browsers talk to:
// it checks class codes, receives finished games and holds them until the
// instructor's master app collects them. Students never need to reach the
// instructor's laptop, so it works on any network that can browse the web.
//
// Public (students):
//   GET  /s/{code}                 -> {code, scenario} if the session is open
//   POST /s/{code}/hello           -> record a join   (body: {client_id, nickname})
//                                     -> {ok, nickname}: the name made unique in the class
//   POST /s/{code}/submit          -> store a result  (body: game JSON, text/plain)
//   GET  /{code}                   -> redirect to the student app for that class
//   GET  /                         -> redirect to the student app
// Instructor (Authorization: Bearer ADMIN_TOKEN):
//   PUT    /admin/s/{code}         -> open a session  (body: {scenario})
//   DELETE /admin/s/{code}         -> close a session
//   GET    /admin/s/{code}/results?after={id}  -> new submissions + join count
//   DELETE /admin/s/{code}/data    -> delete everything for a session

import WORDS from "../../shared/nicknames.json";

const CODE_RE = /^[A-HJKMNP-Z2-9]{6}$/;
const ADJ = new Set(WORDS.adjectives);
const ANIMAL = new Set(WORDS.animals);

// "Brave Otter" or "Brave Otter 2": words from the shared list only, so
// nothing a student types can reach the instructor's projector.
function validNickname(name, allowNumber = true) {
  const m = /^([A-Z][a-z]+) ([A-Z][a-z]+)(?: ([2-9]|[1-9][0-9]))?$/.exec(String(name || ""));
  return !!m && ADJ.has(m[1]) && ANIMAL.has(m[2]) && (allowNumber || !m[3]);
}
const MAX_BODY = 100_000;
const MAX_SUBMISSIONS_PER_SESSION = 5_000;
const RETENTION_DAYS = 7;

const now = () => new Date().toISOString();

function corsHeaders(request, env) {
  const origin = request.headers.get("Origin") || "";
  const allowed = (env.ALLOWED_ORIGINS || "").split(",").map(s => s.trim()).filter(Boolean);
  const ok = allowed.includes(origin) || /^http:\/\/(localhost|127\.0\.0\.1)(:\d+)?$/.test(origin);
  return ok ? { "Access-Control-Allow-Origin": origin, "Vary": "Origin" } : {};
}

function timingSafeEqual(a, b) {
  if (a.length !== b.length) return false;
  let diff = 0;
  for (let i = 0; i < a.length; i++) diff |= a.charCodeAt(i) ^ b.charCodeAt(i);
  return diff === 0;
}

async function openSession(env, code) {
  return env.DB.prepare("SELECT code, scenario FROM sessions WHERE code = ? AND closed_at IS NULL")
    .bind(code).first();
}

async function readBody(request) {
  const text = await request.text();
  if (text.length > MAX_BODY) return { error: "payload too large", status: 413 };
  try { return { text, json: JSON.parse(text) }; }
  catch { return { error: "invalid JSON", status: 400 }; }
}

export default {
  async fetch(request, env) {
    const cors = corsHeaders(request, env);
    const json = (obj, status = 200) => new Response(JSON.stringify(obj), {
      status, headers: { ...cors, "Content-Type": "application/json", "Cache-Control": "no-store" }
    });

    if (request.method === "OPTIONS") {
      return new Response(null, { status: 204, headers: {
        ...cors,
        "Access-Control-Allow-Methods": "GET, POST, OPTIONS",
        "Access-Control-Allow-Headers": "Content-Type",
        "Access-Control-Max-Age": "86400"
      }});
    }

    const url = new URL(request.url);
    const parts = url.pathname.split("/").filter(Boolean);
    const m = request.method;

    // ---- instructor endpoints -------------------------------------------
    if (parts[0] === "admin") {
      const auth = request.headers.get("Authorization") || "";
      if (!env.ADMIN_TOKEN || !timingSafeEqual(auth, `Bearer ${env.ADMIN_TOKEN}`)) {
        return json({ error: "unauthorised" }, 401);
      }
      if (parts[1] !== "s" || !parts[2]) return json({ error: "not found" }, 404);
      const code = parts[2].toUpperCase();
      if (!CODE_RE.test(code)) return json({ error: "invalid code" }, 400);

      if (parts.length === 3 && m === "PUT") {
        let body = {};
        try { body = await request.json(); } catch {}
        const scenario = String(body.scenario || "").slice(0, 64);
        await env.DB.prepare(
          "INSERT INTO sessions (code, scenario, created_at) VALUES (?, ?, ?) " +
          "ON CONFLICT(code) DO UPDATE SET scenario = excluded.scenario, closed_at = NULL")
          .bind(code, scenario, now()).run();
        return json({ ok: true, code });
      }
      if (parts.length === 3 && m === "DELETE") {
        await env.DB.prepare("UPDATE sessions SET closed_at = ? WHERE code = ?").bind(now(), code).run();
        return json({ ok: true });
      }
      if (parts.length === 4 && parts[3] === "results" && m === "GET") {
        const after = parseInt(url.searchParams.get("after") || "0", 10) || 0;
        const rows = await env.DB.prepare(
          "SELECT id, received_at, payload FROM submissions WHERE session = ? AND id > ? ORDER BY id LIMIT 500")
          .bind(code, after).all();
        const joins = await env.DB.prepare("SELECT COUNT(*) AS n FROM joins WHERE session = ?").bind(code).first();
        return json({ submissions: rows.results, joined: joins.n });
      }
      if (parts.length === 4 && parts[3] === "data" && m === "DELETE") {
        await env.DB.batch([
          env.DB.prepare("DELETE FROM submissions WHERE session = ?").bind(code),
          env.DB.prepare("DELETE FROM joins WHERE session = ?").bind(code),
          env.DB.prepare("DELETE FROM sessions WHERE code = ?").bind(code)
        ]);
        return json({ ok: true });
      }
      return json({ error: "not found" }, 404);
    }

    // ---- student endpoints ----------------------------------------------
    if (parts.length === 0) return Response.redirect(env.CLIENT_URL, 302);

    if (parts[0] === "s" && parts[1]) {
      // Browsers always send Origin on cross-site requests: refuse other websites
      // outright (CORS alone would only stop them reading the reply).
      if (request.headers.get("Origin") && !cors["Access-Control-Allow-Origin"]) {
        return json({ error: "origin not allowed" }, 403);
      }
      const code = parts[1].toUpperCase();
      if (!CODE_RE.test(code)) return json({ error: "invalid code" }, 400);
      const s = await openSession(env, code);
      if (!s) return json({ error: "code not found or class closed" }, 404);

      if (parts.length === 2 && m === "GET") return json({ code: s.code, scenario: s.scenario });

      if (parts.length === 3 && parts[2] === "hello" && m === "POST") {
        const b = await readBody(request);
        if (b.error) return json({ error: b.error }, b.status);
        const cid = String(b.json.client_id || "").slice(0, 64);
        if (!cid) return json({ error: "missing client_id" }, 400);
        const want = b.json.nickname;
        if (want === undefined || want === null || want === "") {
          await env.DB.prepare("INSERT OR IGNORE INTO joins (session, client_id, at) VALUES (?, ?, ?)")
            .bind(code, cid, now()).run();
          return json({ ok: true });
        }
        if (!validNickname(want, false)) return json({ error: "invalid nickname" }, 400);
        // Keep this student's current name if it is the one asked for
        const mine = await env.DB.prepare("SELECT nickname FROM joins WHERE session = ? AND client_id = ?")
          .bind(code, cid).first();
        if (mine && mine.nickname && (mine.nickname === want || mine.nickname.startsWith(want + " "))) {
          return json({ ok: true, nickname: mine.nickname });
        }
        // Otherwise the first free one of "Brave Otter", "Brave Otter 2", ...
        // (a unique index settles two students claiming the same name at once)
        for (let attempt = 0; attempt < 5; attempt++) {
          const taken = await env.DB.prepare(
            "SELECT nickname FROM joins WHERE session = ? AND client_id != ? AND (nickname = ? OR nickname LIKE ?)")
            .bind(code, cid, want, want + " %").all();
          const used = new Set(taken.results.map(r => r.nickname));
          let name = want;
          for (let k = 2; used.has(name) && k < 100; k++) name = `${want} ${k}`;
          if (used.has(name)) return json({ error: "nickname unavailable" }, 409);
          try {
            await env.DB.prepare(
              "INSERT INTO joins (session, client_id, at, nickname) VALUES (?, ?, ?, ?) " +
              "ON CONFLICT (session, client_id) DO UPDATE SET nickname = excluded.nickname")
              .bind(code, cid, now(), name).run();
            return json({ ok: true, nickname: name });
          } catch (e) {
            if (!/UNIQUE/i.test(String(e))) throw e;
          }
        }
        return json({ error: "busy, try again" }, 503);
      }

      if (parts.length === 3 && parts[2] === "submit" && m === "POST") {
        const b = await readBody(request);
        if (b.error) return json({ error: b.error }, b.status);
        if (b.json.nickname !== undefined && !validNickname(b.json.nickname)) {
          return json({ error: "invalid nickname" }, 400);
        }
        const count = await env.DB.prepare("SELECT COUNT(*) AS n FROM submissions WHERE session = ?").bind(code).first();
        if (count.n >= MAX_SUBMISSIONS_PER_SESSION) return json({ error: "session full" }, 429);
        const r = await env.DB.prepare("INSERT INTO submissions (session, received_at, payload) VALUES (?, ?, ?)")
          .bind(code, now(), b.text).run();
        return json({ ok: true, id: r.meta.last_row_id });
      }
      return json({ error: "not found" }, 404);
    }

    if (parts.length === 1 && m === "GET") {
      const code = parts[0].toUpperCase();
      if (!CODE_RE.test(code)) return json({ error: "not found" }, 404);
      return Response.redirect(`${env.CLIENT_URL}?session=${code}`, 302);
    }

    return json({ error: "not found" }, 404);
  },

  // Daily purge: nothing is kept on Cloudflare for more than RETENTION_DAYS.
  async scheduled(event, env) {
    const cutoff = new Date(Date.now() - RETENTION_DAYS * 864e5).toISOString();
    await env.DB.batch([
      env.DB.prepare("DELETE FROM submissions WHERE received_at < ?").bind(cutoff),
      env.DB.prepare("DELETE FROM joins WHERE at < ?").bind(cutoff),
      env.DB.prepare("DELETE FROM sessions WHERE created_at < ?").bind(cutoff)
    ]);
  }
};
