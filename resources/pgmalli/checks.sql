-- The CHECKs of the schemas pgmalli.given names (a JSON array) and the columns they may hold for,
-- as a single JSON document. The search_path is the connection's own, unlike ir.sql's: the text
-- of a CHECK names what is off it qualified, and pgmalli.impl.checks runs that text under the same.
WITH RECURSIVE rels AS (
  SELECT c.oid, n.nspname, c.relname, c.relkind, c.relispartition
  FROM pg_catalog.pg_class c JOIN pg_catalog.pg_namespace n ON n.oid = c.relnamespace
  WHERE c.relkind IN ('r', 'p', 'f', 'v', 'm')
    AND n.nspname::text IN (SELECT g.value FROM pg_catalog.jsonb_array_elements_text(pg_catalog.current_setting('pgmalli.given')::pg_catalog.jsonb) AS g(value))
), cols AS (
  SELECT r.nspname, r.relname, r.relkind IN ('r', 'p', 'f') AND NOT r.relispartition AND a.attislocal AS written, a.*
  FROM rels r JOIN pg_catalog.pg_attribute a ON a.attrelid = r.oid AND a.attnum > 0 AND NOT a.attisdropped
), types AS (
  -- the type of each column, then what a domain is of and what an array holds, in turn
  SELECT c.attrelid, c.attnum, 0 AS depth, false AS element, c.atttypid AS typid, c.atttypmod AS typmod FROM cols c
  UNION ALL
  SELECT w.attrelid, w.attnum, w.depth + 1, w.element OR t.typtype <> 'd',
         CASE WHEN t.typtype = 'd' THEN t.typbasetype ELSE t.typelem END,
         CASE WHEN t.typtype = 'd' THEN t.typtypmod ELSE -1 END
  FROM types w JOIN pg_catalog.pg_type t ON t.oid = w.typid
  WHERE t.typtype = 'd' OR (t.typcategory = 'A' AND t.typelem <> 0)
), bases AS (
  SELECT DISTINCT ON (w.attrelid, w.attnum) w.* FROM types w WHERE NOT w.element ORDER BY w.attrelid, w.attnum, w.depth DESC
), domains AS (
  SELECT w.attrelid, w.attnum, w.element, t.oid, t.typnotnull FROM types w JOIN pg_catalog.pg_type t ON t.oid = w.typid WHERE t.typtype = 'd'
)
SELECT pg_catalog.jsonb_build_object(
  'schemas', (SELECT pg_catalog.jsonb_agg(n.nspname) FROM pg_catalog.pg_namespace n),
  'columns', (SELECT pg_catalog.jsonb_agg(pg_catalog.jsonb_build_object(
      'table', c.nspname || '.' || c.relname, 'column', c.attname, 'name', t.typname, 'builtin', t.typnamespace = 'pg_catalog'::pg_catalog.regnamespace,
      -- with its length, scale and collation: a CHECK's comparison may depend on them
      'type', pg_catalog.format_type(b.typid, b.typmod)
              || COALESCE((SELECT ' COLLATE ' || pg_catalog.quote_ident(n.nspname) || '.' || pg_catalog.quote_ident(l.collname)
                           FROM pg_catalog.pg_collation l JOIN pg_catalog.pg_namespace n ON n.oid = l.collnamespace
                           WHERE l.oid = c.attcollation AND l.oid <> t.typcollation), ''),
      'category', t.typcategory,
      'labels', (SELECT pg_catalog.jsonb_agg(e.enumlabel ORDER BY e.enumsortorder) FROM pg_catalog.pg_enum e WHERE e.enumtypid = t.oid),
      'not_null', c.attnotnull OR EXISTS (SELECT FROM domains d WHERE d.attrelid = c.attrelid AND d.attnum = c.attnum AND NOT d.element AND d.typnotnull))
      ORDER BY c.nspname, c.relname, c.attnum)
    FROM cols c JOIN bases b ON b.attrelid = c.attrelid AND b.attnum = c.attnum JOIN pg_catalog.pg_type t ON t.oid = b.typid),
  'checks', (SELECT pg_catalog.jsonb_agg(x.doc ORDER BY x.nspname, x.relname, x.conname) FROM (
      SELECT r.nspname, r.relname, k.conname, pg_catalog.jsonb_build_object(
        'table', r.nspname || '.' || r.relname, 'relation', r.relname, 'constraint', k.conname, 'key', k.conkey,
        'columns', (SELECT pg_catalog.jsonb_agg(a.attname ORDER BY a.attnum) FROM pg_catalog.pg_attribute a
                    WHERE a.attrelid = r.oid AND a.attnum > 0 AND a.attnum = ANY (k.conkey)),
        'sql', pg_catalog.pg_get_expr(k.conbin, k.conrelid),
        -- a copy of a CHECK read too: not where its parent is of a schema not read
        'inherited', NOT k.conislocal AND EXISTS (SELECT FROM pg_catalog.pg_inherits i JOIN rels p ON p.oid = i.inhparent WHERE i.inhrelid = r.oid),
        'not_valid', NOT k.convalidated,
        -- PostgreSQL 18 has conenforced; a foreign table's CHECK PostgreSQL leaves to the other server
        'not_enforced', r.relkind = 'f' OR COALESCE(pg_catalog.to_jsonb(k) ->> 'conenforced', 'true') = 'false') AS doc
      FROM rels r JOIN pg_catalog.pg_constraint k ON k.conrelid = r.oid AND k.contype = 'c'
      UNION ALL
      SELECT n.nspname, t.typname, k.conname, pg_catalog.jsonb_build_object(
        'domain', n.nspname || '.' || t.typname, 'constraint', k.conname,
        'sql', pg_catalog.pg_get_expr(k.conbin, 0), 'not_valid', NOT k.convalidated,
        'on', (SELECT pg_catalog.jsonb_agg(pg_catalog.jsonb_build_object('table', c.nspname || '.' || c.relname, 'column', c.attname, 'element', d.element, 'written', c.written)
                                           ORDER BY c.nspname, c.relname, c.attnum)
               FROM domains d JOIN cols c ON c.attrelid = d.attrelid AND c.attnum = d.attnum WHERE d.oid = t.oid)) AS doc
      FROM pg_catalog.pg_type t JOIN pg_catalog.pg_namespace n ON n.oid = t.typnamespace
      JOIN pg_catalog.pg_constraint k ON k.contypid = t.oid AND k.contype = 'c'
      WHERE t.oid IN (SELECT d.oid FROM domains d)) AS x))::text;
