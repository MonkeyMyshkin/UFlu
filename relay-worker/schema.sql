-- SPDX-License-Identifier: GPL-3.0-or-later
-- UFlu relay Worker: D1 schema. Holds sessions and results only until the
-- instructor's master app has copied them; purged after 7 days regardless.
CREATE TABLE IF NOT EXISTS sessions (
  code TEXT PRIMARY KEY,
  scenario TEXT NOT NULL,
  created_at TEXT NOT NULL,
  closed_at TEXT
);
CREATE TABLE IF NOT EXISTS submissions (
  id INTEGER PRIMARY KEY AUTOINCREMENT,
  session TEXT NOT NULL,
  received_at TEXT NOT NULL,
  payload TEXT NOT NULL
);
CREATE INDEX IF NOT EXISTS submissions_session ON submissions (session, id);
CREATE TABLE IF NOT EXISTS joins (
  session TEXT NOT NULL,
  client_id TEXT NOT NULL,
  at TEXT NOT NULL,
  nickname TEXT,
  PRIMARY KEY (session, client_id)
);
CREATE UNIQUE INDEX IF NOT EXISTS joins_nickname ON joins (session, nickname);
