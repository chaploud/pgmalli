# pgmalli

- Read docs/queries.md "Not checked" and the issues labeled `debt`, closed ones too (`gh issue list
  --label debt --state all`), before changing how arguments, literals or problems are typed: they
  say what is known to be wrong, and what was settled and why. Fixing one, close it from the commit
  (`Fixes #n`).
- Never refuse what PostgreSQL takes, but the rules of docs/queries.md "Stricter than PostgreSQL".
  A new strictness needs a rule there, which accept-test checks stricter.edn against.
- How to run the checks, and which need docker: CONTRIBUTING.md and `bb tasks`.
