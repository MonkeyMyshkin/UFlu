-- Applied 2026-12-17 to the existing D1 database (schema.sql has the result).
ALTER TABLE joins ADD COLUMN nickname TEXT;
CREATE UNIQUE INDEX IF NOT EXISTS joins_nickname ON joins (session, nickname);
