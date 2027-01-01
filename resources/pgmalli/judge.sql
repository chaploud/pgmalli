-- What PostgreSQL says of each value of each try pgmalli.given holds (a JSON array of {"from",
-- "type", "sql", "values", "read-as"}), as JSON arrays alike: true and false of the CHECK (NULL passes),
-- {"held"} for true where the type holds another number (0.5 as 1 in numeric(10)) or another text ('a'
-- padded in char(2)), the text of it, {"type"} where the
-- column's type refuses the value, {"error"} where the CHECK raises, each with what it says. Each value is a
-- subtransaction of its own, so one that raises leaves the others judged.
DO $pgmalli$
DECLARE
  try jsonb; val jsonb; ok boolean; held jsonb; said jsonb; verdicts jsonb := '[]';
BEGIN
  FOR try IN SELECT g.value FROM pg_catalog.jsonb_array_elements(pg_catalog.current_setting('pgmalli.given')::jsonb) AS g(value) LOOP
    said := '[]';
    FOR val IN SELECT g.value FROM pg_catalog.jsonb_array_elements(try -> 'values') AS g(value) LOOP
      BEGIN
        -- jsonb_to_record reads a value as an assignment does: a cast would cut 'abc' to varchar(2)
        EXECUTE 'SELECT pg_catalog.to_jsonb(r.v) FROM pg_catalog.jsonb_to_record($1) AS r(v ' || (try ->> 'type') || ')'
          INTO held USING pg_catalog.jsonb_build_object('v', val);
      EXCEPTION WHEN OTHERS THEN
        said := said || pg_catalog.jsonb_build_array(pg_catalog.jsonb_build_object('type', SQLERRM));
        CONTINUE;
      END;
      BEGIN
        EXECUTE 'SELECT COALESCE((' || (try ->> 'sql') || '), true) FROM pg_catalog.jsonb_to_record($1) AS ' || (try ->> 'from')
          INTO ok USING pg_catalog.jsonb_build_object(try ->> 'column', val);
        said := said || CASE WHEN ok AND pg_catalog.jsonb_typeof(held) = try ->> 'read-as'
                              AND CASE try ->> 'read-as' WHEN 'number' THEN held::numeric <> (val #>> '{}')::numeric ELSE (held #>> '{}') COLLATE "C" <> (val #>> '{}') COLLATE "C" END
                        THEN pg_catalog.jsonb_build_array(pg_catalog.jsonb_build_object('held', held #>> '{}')) ELSE pg_catalog.jsonb_build_array(ok) END;
      -- a failed ASSERT is none of OTHERS
      EXCEPTION WHEN OTHERS OR assert_failure THEN
        said := said || pg_catalog.jsonb_build_array(pg_catalog.jsonb_build_object('error', SQLERRM));
      END;
    END LOOP;
    verdicts := verdicts || pg_catalog.jsonb_build_array(said);
  END LOOP;
  PERFORM pg_catalog.set_config('pgmalli.verdicts', verdicts::text, true);
END
$pgmalli$;
SELECT pg_catalog.current_setting('pgmalli.verdicts');
