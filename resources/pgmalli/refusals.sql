-- Which values of each column some row passes the CHECK with, of every combination of the values
-- given of its columns (NULL passes). pgmalli.given is {"most", "checks": [{"relation", "sql", "columns":
-- [{"name", "type", "values"}]}]}; of each CHECK, as a JSON array: {"typed", "passed"}, for each column the
-- indexes of the values its type takes and of those a row passes with; {"error"} where the CHECK raises for
-- a combination, what it says; {"many"}, their number, where that is more than "most" of 100 bytes each.
DO $pgmalli$
DECLARE
  given jsonb := pg_catalog.current_setting('pgmalli.given')::jsonb;
  chk jsonb; col jsonb; val jsonb; i integer; n integer; many numeric;
  bytes numeric; kept jsonb; typed jsonb; passed jsonb; sources text; names text; aggs text; verdicts jsonb := '[]';
BEGIN
  PERFORM pg_catalog.set_config('jit', 'off', true);
  FOR chk IN SELECT g.value FROM pg_catalog.jsonb_array_elements(given -> 'checks') AS g(value) LOOP
    typed := '[]'; many := 1; bytes := 0; n := 0; sources := NULL; names := NULL; aggs := NULL;
    FOR col IN SELECT g.value FROM pg_catalog.jsonb_array_elements(chk -> 'columns') AS g(value) LOOP
      kept := '[]'; i := 0; n := n + 1;
      FOR val IN SELECT g.value FROM pg_catalog.jsonb_array_elements(col -> 'values') AS g(value) LOOP
        BEGIN
          -- jsonb_to_record reads a value as an assignment does: a cast would cut 'abc' to varchar(2)
          EXECUTE 'SELECT r.v FROM pg_catalog.jsonb_to_record($1) AS r(v ' || (col ->> 'type') || ')' USING pg_catalog.jsonb_build_object('v', val);
          kept := kept || pg_catalog.jsonb_build_array(pg_catalog.jsonb_build_object('i', i, 'v', val));
        EXCEPTION WHEN OTHERS THEN NULL;
        END;
        i := i + 1;
      END LOOP;
      typed := typed || pg_catalog.jsonb_build_array(kept);
      many := many * pg_catalog.jsonb_array_length(kept);
      bytes := bytes + pg_catalog.octet_length(kept::text) / GREATEST(pg_catalog.jsonb_array_length(kept), 1);
      sources := pg_catalog.concat_ws(', ', sources, pg_catalog.format('c%s AS MATERIALIZED (SELECT r.* FROM pg_catalog.jsonb_to_recordset($1 -> %s) AS r(i integer, v %s))', n, n - 1, col ->> 'type'));
      names := pg_catalog.concat_ws(', ', names, pg_catalog.format('c%s.v AS %I', n, col ->> 'name'));
      aggs := pg_catalog.concat_ws(', ', aggs, pg_catalog.format('COALESCE(pg_catalog.jsonb_agg(DISTINCT c%s.i), ''[]'')', n));
    END LOOP;
    IF many * GREATEST(bytes / 100, 1) > (given ->> 'most')::numeric THEN
      verdicts := verdicts || pg_catalog.jsonb_build_array(pg_catalog.jsonb_build_object('many', many));
      CONTINUE;
    END IF;
    BEGIN
      -- the CHECK in a scope of its own, which no name here is in
      EXECUTE 'WITH ' || sources || ' SELECT pg_catalog.jsonb_build_array(' || aggs || ') FROM '
              || (SELECT pg_catalog.string_agg('c' || g.k, ', ') FROM pg_catalog.generate_series(1, n) AS g(k))
              || ' WHERE COALESCE((SELECT (' || (chk ->> 'sql') || ') FROM (SELECT ' || names || ') AS ' || pg_catalog.quote_ident(chk ->> 'relation') || '), true)'
        INTO passed USING typed;
      verdicts := verdicts || pg_catalog.jsonb_build_array(pg_catalog.jsonb_build_object('passed', passed, 'typed',
        (SELECT pg_catalog.jsonb_agg(pg_catalog.jsonb_path_query_array(t.value, '$[*].i') ORDER BY t.k) FROM pg_catalog.jsonb_array_elements(typed) WITH ORDINALITY AS t(value, k))));
    -- a failed ASSERT and a statement_timeout are none of OTHERS
    EXCEPTION WHEN OTHERS OR assert_failure OR query_canceled THEN
      verdicts := verdicts || pg_catalog.jsonb_build_array(pg_catalog.jsonb_build_object('error', SQLERRM));
    END;
  END LOOP;
  PERFORM pg_catalog.set_config('pgmalli.verdicts', verdicts::text, true);
END
$pgmalli$;
SELECT pg_catalog.current_setting('pgmalli.verdicts');
