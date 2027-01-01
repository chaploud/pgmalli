(ns pgmalli.checks
  "The database's CHECKs, which no generated schema holds, beside the malli schemas an application
   writes for the same columns: a test that the two have not drifted apart (README.md#checks).

   pgmalli never decides what a CHECK means. PostgreSQL evaluates it, and its text is only searched
   for values to try. Both functions read the database of the config generate! takes, in
   read-only transactions, under the connection's own search_path; drift runs the functions
   the CHECKs call."
  (:require [pgmalli.impl.checks :as checks]
            [pgmalli.impl.files :as files]))

(defn constraints
  "[{:table :columns :constraint :sql} ...], the CHECKs of config's schemas, sorted: :columns those it
   reads ([:public.posts/likes]), :sql its expression as PostgreSQL prints it. A domain's has
   :domain in place of :table, and the columns of the domain, or of a domain over it. :not-valid
   true where old rows may break it, :not-enforced true where PostgreSQL holds no row to it. The copies
   partitions and inheriting tables have are left out."
  [config]
  (checks/own (:checks (checks/read-database (files/config config)))))

(defn drift
  "How declarations differ from the CHECKs of config's schemas, as data; a difference throws nothing.
   declarations is {:schema.table/column schema}, as registry's :shapes, a malli schema or
   {:schema schema :narrower? true :values [v ...]}: :narrower? where the schema refuses on purpose
   some of what the CHECKs take, :values more values to try. opts: :registry, a malli registry of
   your own names.

   {:drift      [{:column :refused-by :values :checks :message} ...]
    :unverified [{:column :reason :checks :message} ...]
    :undeclared [{:table :columns :constraint :sql :reason :refuses :unknown} ...]
    :documents  [column ...]}

   :drift, :refused-by :check where a CHECK refuses what the schema takes, :schema where the schema
   refuses what the column's type and every CHECK over it alone take.
   :unverified, a declared column no CHECK was compared with, or one of its CHECKs that could not
   be: :no-check, :multi-column (with :values, those the schema takes and such a CHECK refuses
   whatever its other columns hold), :system-column, :not-enforced, :array, :array-element,
   :values-needed (a regex, a function, a long text's length), :no-candidates (no value tried that
   both take, or none that both refuse: give :values), :errored.
   :undeclared, the CHECKs no declaration is for: :undeclared, or what reads no one column,
   :multi-column, :whole-row, :system-column, :no-column, or :not-enforced. Those of :undeclared and
   :multi-column have :refuses, {column [value ...]}, the values tried that the CHECK refuses whatever
   its other columns hold, and :unknown, {column why}, the columns the values tried do not tell of,
   both of the columns not declared.
   :documents, the declared json and jsonb columns no CHECK reads; a document's schema is always
   taken as :narrower?.

   The values tried are the same each time. That they agree, or show no limit, is
   no proof for the rest."
  ([config declarations] (drift config declarations {}))
  ([config declarations opts] (checks/drift config declarations opts)))
