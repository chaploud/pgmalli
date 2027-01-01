(ns pgmalli.checks-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [pgmalli.checks :as checks]
            [pgmalli.impl.checks :as impl]
            [pgmalli.test-db :as db :refer [*db* exec-sql! with-postgres]]))

(use-fixtures :once with-postgres)

(defn- schema!
  "A new schema app of sql."
  [sql]
  (exec-sql! (str "DROP SCHEMA IF EXISTS app CASCADE; CREATE SCHEMA app; SET search_path TO app;\n" sql)))

(defn- config [] {:db *db* :schemas ["app"]})

(defn- drift
  ([declarations] (drift declarations {}))
  ([declarations opts] (checks/drift (config) declarations opts)))

(defn- found
  "What matters of drift's findings: [column refused-by values constraints]."
  [declarations]
  (for [{:keys [column refused-by values checks]} (:drift (drift declarations))]
    [column refused-by values (map :constraint checks)]))

(defn- reasons
  "[column reason constraints] of the unverified."
  [result]
  (for [{:keys [column reason checks]} (:unverified result)] [column reason (map :constraint checks)]))

(def ^:private agreed {:drift [] :unverified [] :undeclared [] :documents []})

(defmacro ^:private with-db [& body] `(when *db* ~@body))

(deftest the-checks-are-read-as-data
  (with-db
    (schema! "CREATE DOMAIN pos AS integer CONSTRAINT pos_min CHECK (VALUE > 0);
              CREATE DOMAIN small_pos AS pos CONSTRAINT pos_max CHECK (VALUE < 100);
              CREATE TABLE t (n integer CHECK (n >= 0), m integer, d small_pos, \"Odd Name\" text CONSTRAINT \"Odd\" CHECK (\"Odd Name\" <> ''),
                              CONSTRAINT both_cols CHECK (n <= m), CONSTRAINT constant CHECK (true));
              ALTER TABLE t ADD CONSTRAINT late CHECK (m < 10) NOT VALID;
              CREATE TABLE child () INHERITS (t);
              CREATE TABLE p (k integer CONSTRAINT p_k CHECK (k > 0)) PARTITION BY LIST (k);
              CREATE TABLE p1 PARTITION OF p FOR VALUES IN (1);")
    (is (= [{:columns [:app.p/k] :constraint "p_k" :sql "(k > 0)" :table "app.p"}
            {:columns [:app.child/d :app.t/d] :constraint "pos_min" :sql "(VALUE > 0)" :domain "app.pos"}
            {:columns [:app.child/d :app.t/d] :constraint "pos_max" :sql "((VALUE)::integer < 100)" :domain "app.small_pos"}
            {:columns [(keyword "app.t" "Odd Name")] :constraint "Odd" :sql "(\"Odd Name\" <> ''::text)" :table "app.t"}
            {:columns [:app.t/n :app.t/m] :constraint "both_cols" :sql "(n <= m)" :table "app.t"}
            {:columns [] :constraint "constant" :sql "true" :table "app.t"}
            {:columns [:app.t/m] :constraint "late" :sql "(m < 10)" :table "app.t" :not-valid true}
            {:columns [:app.t/n] :constraint "t_n_check" :sql "(n >= 0)" :table "app.t"}]
           (checks/constraints (config))))))

(deftest a-schema-of-the-checks-meaning-is-no-drift
  (with-db
    (schema! "CREATE TABLE t (status text NOT NULL CHECK (status IN ('a', 'b')), n integer CHECK (n >= 0), r numeric(5,2) CHECK (r BETWEEN 0 AND 1),
                              name varchar(20) CHECK (char_length(name) BETWEEN 2 AND 10), day date CHECK (day >= '2020-01-01'));")
    (is (= agreed (drift {:app.t/status [:enum "a" "b"]
                          :app.t/n [:int {:min 0}]
                          :app.t/r [:and decimal? [:>= 0] [:<= 1]]
                          :app.t/name [:string {:min 2 :max 10}]
                          :app.t/day {:schema [:fn #(not (.isBefore ^java.time.LocalDate % (java.time.LocalDate/of 2020 1 1)))]
                                       :values [(java.time.LocalDate/of 2019 12 31) (java.time.LocalDate/of 2020 1 1)]}})))))

(deftest what-either-side-alone-takes-is-drift
  (with-db
    (schema! "CREATE TABLE t (status text CONSTRAINT st CHECK (status IN ('a', 'b', 'archived')), n integer CONSTRAINT mn CHECK (n > 0) CONSTRAINT mx CHECK (n < 10));")
    (testing "a choice the CHECK alone has, and one the schema alone has"
      (is (= [[:app.t/status :check ["gone"] ["st"]] [:app.t/status :schema ["archived"] ["st"]]]
             (found {:app.t/status [:enum "a" "b" "gone"]}))))
    (testing "looser, under the CHECK that refuses"
      (is (= [[:app.t/n :check [0] ["mn"]]] (found {:app.t/n [:int {:min 0 :max 9}]}))))
    (testing "stricter, under all that take it"
      (is (= [[:app.t/n :schema [9] ["mn" "mx"]]] (found {:app.t/n [:int {:min 1 :max 8}]}))))
    (testing "narrower on purpose, where the other direction is still drift"
      (is (= agreed (-> (drift {:app.t/status {:schema [:enum "a"] :narrower? true} :app.t/n [:int {:min 1 :max 9}]}))))
      (is (= [[:app.t/status :check ["gone"] ["st"]]] (found {:app.t/status {:schema [:enum "a" "gone"] :narrower? true}}))))
    (testing "what a finding says"
      (is (= {:column :app.t/n :refused-by :check :values [0] :checks [{:constraint "mn" :sql "(n > 0)"}]
              :message ":app.t/n: the schema takes 0, which mn refuses, so a write of it fails: change the one that is wrong"}
             (first (:drift (drift {:app.t/n [:int {:min 0 :max 9}]}))))))))

(deftest a-text-is-judged-as-the-keyword-the-application-holds
  (with-db
    (schema! "CREATE TABLE t (k text CHECK (k IN ('a', 'n/b')), arr text CHECK (arr = ANY ('{x,y}')));
              CREATE TYPE mood AS ENUM ('ok', 'sad', 'old'); CREATE TABLE e (m mood CONSTRAINT m CHECK (m <> 'old'));")
    (is (= [] (found {:app.t/k [:enum :a :n/b] :app.t/arr [:enum :x :y] :app.e/m [:enum :ok :sad]})))
    (is (= [[:app.t/arr :schema ["y"] ["t_arr_check"]] [:app.t/k :check [:n/c] ["t_k_check"]] [:app.t/k :schema ["n/b"] ["t_k_check"]]]
           (found {:app.t/k [:enum :a :n/c] :app.t/arr [:enum :x]})))
    (is (= [[:app.e/m :check [:old] ["m"]]] (found {:app.e/m [:enum :ok :sad :old]})))))

(deftest a-check-dropped-is-unverified
  (with-db
    (schema! "CREATE TABLE t (status text CHECK (status IN ('a', 'b')));")
    (is (= agreed (drift {:app.t/status [:enum "a" "b"]})))
    (exec-sql! "ALTER TABLE app.t RENAME CONSTRAINT t_status_check TO renamed;")
    (is (= agreed (drift {:app.t/status [:enum "a" "b"]})) "its name is no part of what is compared")
    (exec-sql! "ALTER TABLE app.t DROP CONSTRAINT renamed;")
    (is (= [[:app.t/status :no-check []]] (reasons (drift {:app.t/status [:enum "a" "b"]}))))))

(deftest a-check-of-several-columns-is-unverified-only-where-nothing-else-was-compared
  (with-db
    (schema! "CREATE TABLE t (a integer CONSTRAINT a_min CHECK (a >= 0), b integer, c integer CONSTRAINT c_div CHECK (10 / c > 0),
                              CONSTRAINT a_b CHECK (a <= b));")
    (testing "a column of such a CHECK alone"
      (let [r (drift {:app.t/b [:int {:min 0}]})]
        (is (= [[:app.t/b :multi-column ["a_b"]]] (reasons r)))
        (is (= [["a_b" :multi-column] ["a_min" :undeclared] ["c_div" :undeclared]] (map (juxt :constraint :reason) (:undeclared r))))))
    (testing "a column with one of its own, compared"
      (let [r (drift {:app.t/a [:int {:min 0}]})]
        (is (= [] (:drift r) (:unverified r)))
        (is (= [["a_b" :multi-column] ["c_div" :undeclared]] (map (juxt :constraint :reason) (:undeclared r))))))
    (testing "a column with one compared and one that could not be judged"
      (exec-sql! "ALTER TABLE app.t ADD CONSTRAINT c_min CHECK (c >= 0);")
      (let [r (drift {:app.t/c {:schema [:int {:min 0 :max 10}] :narrower? true}})]
        (is (= [] (:drift r)))
        (is (= [[:app.t/c :errored ["c_div"]]] (reasons r)))
        (is (= [0] (:values (first (:unverified r)))))
        (is (= "division by zero" (:error (first (:unverified r)))))))))

(deftest a-domains-check-is-its-columns
  (with-db
    (schema! "CREATE DOMAIN pos AS integer CONSTRAINT pos_min CHECK (VALUE > 0);
              CREATE DOMAIN small_pos AS pos CONSTRAINT pos_max CHECK (VALUE < 100);
              CREATE TABLE t (other pos NOT NULL, d small_pos CONSTRAINT even CHECK (d % 2 = 0), ds pos[]);")
    (is (= [[:app.t/d :check [0] ["pos_min"]] [:app.t/d :check [100] ["pos_max"]] [:app.t/d :check [1 99 3] ["even"]]]
           (found {:app.t/d {:schema [:int {:min 0 :max 100}] :narrower? true}})))
    (is (= [[:app.t/ds :array-element ["pos_min"]]] (reasons (drift {:app.t/ds [:vector pos-int?]}))))))

(deftest null-is-the-columns-to-say
  (with-db
    (schema! "CREATE TABLE t (a integer CHECK (a > 0), b integer CONSTRAINT b_some CHECK (b IS NOT NULL AND b > 0), c integer NOT NULL CHECK (c IS NOT NULL AND c > 0));")
    (is (= [] (found {:app.t/a [:int {:min 1}] :app.t/b [:int {:min 1}] :app.t/c [:maybe [:int {:min 1}]]})))
    (is (= [[:app.t/b :check [nil] ["b_some"]]] (found {:app.t/a [:maybe [:int {:min 1}]] :app.t/b [:maybe [:int {:min 1}]]})))))

(deftest names-need-no-care
  (with-db
    (schema! "CREATE TABLE \"Odd \"\"T\" (\"Col x\" text CONSTRAINT \"it's\" CHECK (\"Col x\" IN ('it''s', 'back\\slash', '$pgmalli$')), \"value\" integer CHECK (\"value\" > 0), v integer CHECK (v > 0), \"t\" integer CHECK (\"t\" > 0));")
    (is (= agreed (drift {(keyword "app.Odd \"T" "Col x") [:enum "it's" "back\\slash" "$pgmalli$"]
                          (keyword "app.Odd \"T" "value") [:int {:min 1}] (keyword "app.Odd \"T" "v") [:int {:min 1}] (keyword "app.Odd \"T" "t") [:int {:min 1}]})))))

(deftest what-a-type-refuses-is-no-drift-of-a-check
  (with-db
    (schema! "CREATE TABLE t (s varchar(3) CHECK (s <> ''), n smallint CHECK (n >= 0), r numeric(4,2) CHECK (r < 10));")
    (is (= [] (found {:app.t/s [:string {:min 1}] :app.t/n [:int {:min 0}]})) "a text past varchar(3) is not cut to it")
    (is (= [[:app.t/r :check [9.999M] ["t_r_check"]]] (found {:app.t/r {:schema [:and decimal? [:< 10]] :values [9.999M]}}))
        "9.999 is rounded to 10.00, as a write rounds it")))

(deftest a-json-column
  (with-db
    (schema! "CREATE TABLE t (doc jsonb NOT NULL CONSTRAINT obj CHECK (jsonb_typeof(doc) = 'object'), kinded jsonb CONSTRAINT kind CHECK (kinded ? 'kind'), free jsonb, free_json json);")
    (let [shape [:map [:prompt :string] [:n {:optional true} :int]]]
      (is (= {:drift [] :unverified [] :documents [:app.t/free :app.t/free_json]}
             (dissoc (drift {:app.t/doc shape :app.t/kinded [:map [:kind [:enum :a :b]]] :app.t/free shape :app.t/free_json shape}) :undeclared))
          "a shape names keys no CHECK does, and one no CHECK reads is listed apart")
      (is (= [[:app.t/doc :check [[]] ["obj"]] [:app.t/kinded :check [{:prompt "a"}] ["kind"]]]
             (found {:app.t/doc [:or shape [:vector :int]] :app.t/kinded shape}))))))

(deftest a-schema-nothing-tells-apart-is-unverified
  (with-db
    (schema! "CREATE TABLE t (code text CONSTRAINT code CHECK (code ~ '^[A-Z]{3}$'), tags text[] CONSTRAINT tags CHECK (cardinality(tags) < 3), at timestamptz CONSTRAINT at CHECK (at > '2020-01-01'), x integer CONSTRAINT x CHECK (x <> 77), sys integer CONSTRAINT sys CHECK (sys > 0 AND tableoid > 0));")
    (is (= [[:app.t/at :no-candidates ["at"]] [:app.t/code :values-needed ["code"]] [:app.t/sys :system-column ["sys"]] [:app.t/tags :array ["tags"]]]
           (reasons (drift {:app.t/code {:schema [:re #"^[A-Z]{3}$"] :narrower? true} :app.t/tags [:vector :string] :app.t/at inst? :app.t/sys [:int {:min 1}]}))))
    (testing "values of its own"
      (is (= {:drift [] :unverified []}
             (select-keys (drift {:app.t/code {:schema [:re #"^[A-Z]{3}$"] :values ["ABC"]}
                                  :app.t/tags {:schema [:vector {:max 2} :string] :values [["a"] ["a" "b" "c"]]}
                                  :app.t/at {:schema [:fn #(.isAfter ^java.time.Instant % (java.time.Instant/parse "2020-01-02T00:00:00Z"))]
                                             :values [(java.time.Instant/parse "2021-01-01T00:00:00Z") (java.time.Instant/parse "2019-01-01T00:00:00Z")]}})
                          [:drift :unverified]))))
    (is (= [[:app.t/x :check [77] ["x"]]] (found {:app.t/x :int})) "a value of the CHECK's text")))

(deftest a-check-that-raises-hides-no-other
  (with-db
    (schema! "CREATE FUNCTION picky(text) RETURNS boolean LANGUAGE plpgsql IMMUTABLE AS $$ BEGIN IF $1 = 'bad' THEN RAISE 'no %', $1; END IF; RETURN $1 <> ''; END $$;
              CREATE TABLE t (a text CONSTRAINT a CHECK (app.picky(a)), n integer CONSTRAINT n CHECK (n > 0));")
    (let [r (drift {:app.t/a {:schema [:string {:min 1}] :values ["bad"]} :app.t/n [:int {:min 0}]})]
      (is (= [[:app.t/n :check [0]]] (map (juxt :column :refused-by :values) (:drift r))))
      (is (= [[:app.t/a :errored ["a"]]] (reasons r)))
      (is (= {:values ["bad"] :error "no bad"} (select-keys (first (:unverified r)) [:values :error]))))))

(deftest nothing-is-written-and-the-same-is-found-twice
  (with-db
    (schema! "CREATE TABLE log (x text); CREATE SEQUENCE s;
              CREATE FUNCTION noisy(integer) RETURNS boolean LANGUAGE plpgsql AS $$ BEGIN INSERT INTO app.log VALUES ('called'); RETURN true; END $$;
              CREATE TABLE t (a integer CONSTRAINT a CHECK (app.noisy(a)), b text CONSTRAINT b CHECK (b IN ('x', 'y')));")
    (let [ds {:app.t/a :int :app.t/b [:enum "x" "z"]} r (drift ds)]
      (is (= r (drift ds)))
      (is (= [[:app.t/a :errored ["a"]]] (reasons r)))
      (is (str/includes? (:error (first (:unverified r))) "read-only transaction")))
    (exec-sql! "DO $$ BEGIN IF EXISTS (SELECT FROM app.log) OR EXISTS (SELECT FROM app.t) THEN RAISE 'written'; END IF; END $$;")))

(deftest a-partitions-copy-is-compared-and-not-listed
  (with-db
    (schema! "CREATE TABLE p (k integer CONSTRAINT p_k CHECK (k > 0)) PARTITION BY LIST (k); CREATE TABLE p1 PARTITION OF p FOR VALUES IN (1);")
    (let [r (drift {:app.p1/k [:int {:min 0}]})]
      (is (= [[:app.p1/k [0]]] (map (juxt :column :values) (:drift r))))
      (is (= [:app.p/k] (mapcat :columns (:undeclared r)))))))

(deftest a-check-not-enforced-holds-nothing
  (with-db
    (schema! "CREATE TABLE t (a integer, b integer CONSTRAINT b_min CHECK (b > 0));")
    (when (<= 18 (parse-long @db/major))
      (exec-sql! "ALTER TABLE app.t ADD CONSTRAINT a_min CHECK (a > 0) NOT ENFORCED, ADD CONSTRAINT b_max CHECK (b < 9) NOT ENFORCED;")
      (let [r (drift {:app.t/a [:int {:min 1}] :app.t/b [:int {:min 1}]})]
        (is (= [[:app.t/a :not-enforced ["a_min"]]] (reasons r)))
        (is (= [] (:drift r)))
        (is (= [["a_min" :not-enforced] ["b_max" :not-enforced]] (map (juxt :constraint :reason) (:undeclared r))))))))

(deftest a-bound-no-decimal-writes-is-left-out
  (with-db
    (schema! "CREATE TABLE t (r double precision CHECK (r >= 0 AND r <= 1));")
    (is (= [] (found {:app.t/r [:and number? [:>= 0] [:<= 1] [:not= 1/3] [:< ##Inf]]})))))

(deftest a-registry-of-your-own
  (with-db
    (schema! "CREATE TABLE t (n integer CHECK (n > 0));")
    (doseq [s [:app/pos [:ref :app/pos]]]
      (is (= agreed (drift {:app.t/n s} {:registry {:app/pos [:pg/integer {:min 1}]}}))))))

(deftest a-declaration-that-names-nothing-is-an-error
  (with-db
    (schema! "CREATE TABLE t (status text);")
    (doseq [[re declarations] {#":app.t/statu names no column of the schemas read: app; did you mean: :app.t/status" {:app.t/statu :string}
                               #"did you mean: :app.t/status" {:t/status :string}
                               #"is no column's keyword" {:status :string}
                               #"'s schema \[:nope\] is no malli schema" {:app.t/status [:nope]}
                               #"did you mean: :narrower\?" {:app.t/status {:schema :string :narrower true}}
                               #"should be a map" [:app.t/status]}]
      (is (thrown-with-msg? clojure.lang.ExceptionInfo re (drift declarations))))
    (is (thrown-with-msg? clojure.lang.ExceptionInfo #"schema \"ap\" does not exist in the database" (checks/constraints {:db *db* :schemas ["ap"]})))))

(deftest over-jdbc-alike
  (with-db
    (when-not (System/getProperty "babashka.version")
      (schema! "CREATE TABLE t (s text CONSTRAINT s CHECK (s IN ('a', 'b\\', '?')));")
      (let [ds {:app.t/s [:enum "a" "b\\" "c?"]}]
        (is (= (drift ds) (checks/drift {:db {:datasource (db/datasource)} :schemas ["app"]} ds)))
        (is (= 2 (count (:drift (drift ds)))))))))

(deftest a-schema-of-a-regex-or-a-function-needs-values
  (with-db
    (schema! "CREATE TABLE t (code text CHECK (code ~ '^[a-z]+$'), long text CHECK (char_length(long) <= 200000));")
    (let [re [:re "^[a-z]{1,3}$"]]
      (is (= [[:app.t/code :values-needed ["t_code_check"]]] (reasons (drift {:app.t/code re}))))
      (is (= [[:app.t/code :schema ["abcd"] ["t_code_check"]]] (found {:app.t/code {:schema re :values ["abc" "abcd"]}})))
      (is (= [] (reasons (drift {:app.t/code {:schema [:re "^[a-z]+$"] :values ["abc" "a_b"]}}))))
      (is (= [[:app.t/long :values-needed ["t_long_check"]]] (reasons (drift {:app.t/long [:string {:max 500000}]})))))))

(deftest a-number-the-column-rounds-is-no-drift-of-the-schema
  (with-db
    (schema! "CREATE TABLE t (n numeric(10) CHECK (n BETWEEN 1 AND 5), m numeric(5,2) CHECK (m >= 0.005));")
    (is (= [] (found {:app.t/n [:int {:min 1 :max 5}]})))
    (is (= [[:app.t/n :check [6] ["t_n_check"]]] (found {:app.t/n [:int {:min 1 :max 6}]})))
    (is (= [[:app.t/n :schema [5M] ["t_n_check"]]] (found {:app.t/n [:int {:min 1 :max 4}]})))))

(deftest each-key-of-a-document-is-tried
  (with-db
    (schema! "CREATE TABLE t (d jsonb CHECK (d ? 'kind' AND d->>'kind' IN ('a', 'b')), e jsonb CHECK (e ? 'n' AND (e->>'n')::int BETWEEN 1 AND 5));")
    (is (= [[:app.t/d :check [{:kind :zzz}] ["t_d_check"]]] (found {:app.t/d [:map [:kind [:enum :a :b :zzz]]]})))
    (is (= [[:app.t/e :check [{:n 9} {:n 8}] ["t_e_check"]]] (found {:app.t/e [:map [:n [:int {:min 1 :max 9}]]]})))
    (is (= [] (found {:app.t/d [:map [:kind [:enum :a :b]]]})))))

(deftest a-domains-check-is-declared-by-the-tables-columns
  (with-db
    (schema! "CREATE DOMAIN pos AS integer CONSTRAINT k CHECK (VALUE > 0);
              CREATE TABLE t (n pos) PARTITION BY LIST (n); CREATE TABLE t1 PARTITION OF t FOR VALUES IN (1);
              CREATE VIEW v AS SELECT n FROM t;")
    (is (= agreed (drift {:app.t/n [:int {:min 1}]})))
    (exec-sql! "SET search_path TO app; CREATE TABLE u (n pos, ns pos[]);")
    (is (= [["k" :undeclared]] (map (juxt :constraint :reason) (:undeclared (drift {:app.t/n [:int {:min 1}]})))))
    (is (= [[:app.u/ns :array-element ["k"]]] (reasons (drift {:app.u/ns {:schema [:vector pos-int?] :values [[1] [0]]}}))))))

(deftest a-check-of-not-null-is-told-by-null
  (with-db
    (schema! "CREATE TABLE t (n integer CONSTRAINT nn CHECK (n IS NOT NULL) CONSTRAINT pos CHECK (n > 0), m integer NOT NULL CHECK (m > 0));")
    (is (= agreed (drift {:app.t/n [:int {:min 1}] :app.t/m [:maybe [:int {:min 1}]]})))
    (is (= [[:app.t/n :check [nil] ["nn"]]] (found {:app.t/n [:maybe [:int {:min 1}]]})))))

(deftest what-postgresql-or-a-function-of-the-schema-raises-stops-nothing
  (with-db
    (schema! "CREATE FUNCTION sure(integer) RETURNS boolean LANGUAGE plpgsql AS $$BEGIN ASSERT $1 > 0, 'must be positive'; RETURN true; END$$;
              CREATE TABLE t (n integer CHECK (app.sure(n)), \"a'b\" text CHECK (\"a'b\" IN ('x', 'y')), s text CHECK (s IN ('a', 'b\\c')), u uuid CHECK (u IS NOT NULL));")
    (is (= [[:app.t/n :errored ["t_n_check"]]] (reasons (drift {:app.t/n :int}))))
    (is (= [[(keyword "app.t" "a'b") :schema ["y"] ["t_a'b_check"]]] (found {(keyword "app.t" "a'b") [:enum "x"]})))
    (is (= [[:app.t/s :schema ["b\\c"] ["t_s_check"]]] (found {:app.t/s {:schema [:enum "a"] :values ["a\u0000b"]}})))
    (let [[u] (:unverified (drift {:app.t/u {:schema :string :values ["nonsense"]}}))]
      (is (= :errored (:reason u)))
      (is (str/includes? (:message u) "invalid input syntax for type uuid")))))

(deftest a-partition-of-a-parent-not-read-has-its-own-checks
  (with-db
    (schema! "DROP SCHEMA IF EXISTS app_parent CASCADE; CREATE SCHEMA app_parent;
              CREATE TABLE app_parent.p (k integer CONSTRAINT p_k CHECK (k > 0)) PARTITION BY LIST (k);
              CREATE TABLE app.p1 PARTITION OF app_parent.p FOR VALUES IN (1);")
    (is (= ["p_k"] (map :constraint (checks/constraints (config)))))))

(deftest a-message-says-a-date-and-the-checks-not-compared
  (with-db
    (schema! "CREATE TABLE t (day date CHECK (day >= '2020-01-01'), a integer CHECK (a >= 0), b integer, CONSTRAINT hi CHECK (a <= 10 OR b > 0));")
    (let [says (fn [d] (str/join (map :message (:drift (drift d)))))]
      (is (str/includes? (says {:app.t/day :time/local-date}) "takes 1970-01-01, "))
      (let [d {:app.t/a [:int {:min 0 :max 10}]}]
        (is (= "" (says d)))
        (is (= [[:app.t/a :multi-column ["t_a_check" "hi"]]] (reasons (drift d))))
        (is (= [] (:unverified (drift {:app.t/a {:schema [:int {:min 0 :max 10}] :narrower? true}})))))
      (is (thrown-with-msg? clojure.lang.ExceptionInfo #"should be a malli registry" (drift {} {:registry 3}))))))

(deftest schemas-that-agree-are-no-drift-whatever-the-type-stores-or-the-text-holds
  (with-db
    (schema! "CREATE TYPE mood AS ENUM ('ok', 'sad');
              CREATE FUNCTION known(text) RETURNS boolean LANGUAGE plpgsql AS $$BEGIN IF $1 NOT IN ('a', 'b') THEN RAISE 'unknown %', $1; END IF; RETURN true; END$$;
              CREATE TABLE t (c char(2) CHECK (c <> 'XX'), zip text CHECK (zip IN ('1000001', '1500002')), k text CHECK (k <> ''),
                              m mood CHECK (m IN ('ok', 'sad')), f text CHECK (app.known(f)), ts timestamptz CHECK (ts >= '2020-01-01T00:00:00Z'));")
    (is (= agreed (drift {:app.t/c [:and [:string {:min 2 :max 2}] [:not= "XX"]] :app.t/zip [:enum "1000001" "1500002"] :app.t/k :keyword
                          :app.t/m [:enum :ok :sad] :app.t/f {:schema [:enum "a" "b"] :values ["c"]}
                          :app.t/ts {:schema [:fn #(not (.before ^java.util.Date % #inst "2020-01-01"))] :values [#inst "2020-01-01" #inst "2019-12-31T23:59:59.999"]}})))))

(deftest a-date-is-tried-as-the-instant-it-is-not-in-the-zone-its-text-names
  (is (= #inst "2019-12-31T23:59:59.999" (java.util.Date/from (java.time.Instant/from (java.time.OffsetDateTime/parse (#'impl/sent :other #inst "2019-12-31T23:59:59.999")))))))

(deftest what-the-type-holds-is-what-the-schema-is-asked-of
  (with-db
    (schema! "CREATE TABLE t (c char(2) CHECK (c IN ('a', 'b')), n numeric(3) CHECK (n IN (1, 2)));")
    (is (= [[:app.t/c :schema ["b "] ["t_c_check"]]] (found {:app.t/c [:enum "a "]})))
    (is (= [[:app.t/c :schema ["a " "b "] ["t_c_check"]]] (found {:app.t/c [:enum "a" "b"]})))
    (is (= [] (found {:app.t/c [:enum "a " "b "] :app.t/n [:enum 1 2]})))))

(deftest what-a-nullable-document-or-a-named-alternative-takes-is-tried
  (with-db
    (schema! "CREATE TABLE t (j jsonb CHECK (j ? 'kind' AND j->>'kind' IN ('a', 'b')), o text CHECK (o IN ('x', 'y')), i integer CHECK (i IN (1, 2)));")
    (is (= [[:app.t/i :check [9] ["t_i_check"]] [:app.t/j :check [{:kind "z"}] ["t_j_check"]] [:app.t/o :check ["zz"] ["t_o_check"]]]
           (found {:app.t/j [:maybe [:map [:kind [:enum "a" "z"]]]] :app.t/o [:orn [:p [:enum "x" "y"]] [:q [:= "zz"]]]
                   :app.t/i [:multi {:dispatch #(= 9 %)} [true [:= 9]] [false [:enum 1 2]]]})))
    (is (= [[:app.t/o :values-needed ["t_o_check"]]] (reasons (drift {:app.t/o [:orn [:p [:re "^[xy]$"]]]}))))))

(defn- limits
  "{constraint [refuses, the columns unknown]} of the undeclared."
  [declarations]
  (into {} (for [{:keys [constraint refuses unknown]} (:undeclared (drift declarations))] [constraint [refuses (set (keys unknown))]])))

(deftest what-an-undeclared-check-refuses-whatever-its-other-columns-hold
  (with-db
    (schema! "CREATE TABLE t (i integer, v text, status text NOT NULL, closed timestamptz, lvl integer, a uuid, b uuid, tags text[], n numeric(5,2) NOT NULL, c integer,
                CONSTRAINT choices CHECK ((status = 'x' AND closed IS NULL) OR (status = 'y' AND closed IS NOT NULL)),
                CONSTRAINT choices_cast CHECK (CASE WHEN closed IS NULL THEN status::varchar = ANY (ARRAY['x'::varchar]) ELSE status IN ('y') END),
                CONSTRAINT bound CHECK ((a IS NOT NULL AND lvl <= 4) OR (b IS NOT NULL AND lvl IS NULL)),
                CONSTRAINT bound_beside_a_wide_value CHECK ((a IS NOT NULL AND n <= 2) OR (b IS NOT NULL AND n = 0)),
                CONSTRAINT same CHECK ((status = 'x') = (closed IS NULL)), CONSTRAINT one CHECK (num_nonnulls(a, b) = 1),
                CONSTRAINT sum CHECK (lvl + i <= c),
                CONSTRAINT named_as_the_query_is CHECK (i > 0 OR v = 'q'),
                CONSTRAINT alone CHECK (lvl >= 0), CONSTRAINT elements CHECK (tags <@ ARRAY['x']));")
    (let [none [{} #{}] choices [{:app.t/status ["" " " "a" "A" "0" "zy" "zz"]} #{}]]
      (is (= {"choices" (update-in choices [0 :app.t/status] #(subvec % 0 5)) "choices_cast" (update-in choices [0 :app.t/status] #(subvec % 0 5))
              "bound" [{:app.t/lvl [5]} #{}] "bound_beside_a_wide_value" [{:app.t/n [3M]} #{}]
              "same" none "one" none "sum" none "named_as_the_query_is" none
              "alone" [{:app.t/lvl [-1 -2147483648 -10000 -500000000]} #{}] "elements" [{:app.t/tags [["a"] [0] [1] [1 1] [1 1 1]]} #{}]}
             (limits {}))))))

(deftest what-a-check-of-several-columns-refuses-of-a-declared-one-is-unverified
  (with-db
    (schema! "CREATE TABLE t (status text CONSTRAINT own CHECK (status IN ('x', 'y', 'z')), closed timestamptz, lone text, kind text NOT NULL, code text NOT NULL,
                CONSTRAINT stale CHECK ((status = 'x') = (closed IS NULL) AND status IN ('x', 'y')),
                CONSTRAINT lone CHECK ((lone = 'x' AND closed IS NULL) OR (lone = 'y' AND closed IS NOT NULL)),
                CONSTRAINT zip CHECK (kind <> 'zip' OR code ~ '^[0-9]{5}$'));")
    (let [told (fn [ds] (for [u (:unverified (drift ds))] [(:column u) (:reason u) (:values u) (map :constraint (:checks u))]))]
      (testing "beside a CHECK of its own that agrees"
        (is (= [[:app.t/status :multi-column ["z"] ["stale"]]] (told {:app.t/status [:enum "x" "y" "z"]})))
        (is (= [] (:drift (drift {:app.t/status [:enum "x" "y" "z"]}))) "what every combination tried refuses is no proof")
        (is (str/includes? (:message (first (:unverified (drift {:app.t/status [:enum "x" "y" "z"]})))) "takes \"z\", which stale refuses with every value tried")))
      (testing "once, of a column with no CHECK of its own"
        (is (= [[:app.t/lone :multi-column ["w"] ["lone"]]] (told {:app.t/lone [:enum "x" "y" "w"]})))
        (is (= [[:app.t/lone :multi-column nil ["lone"]]] (told {:app.t/lone [:enum "x" "y"]}))))
      (testing "not among the undeclared"
        (is (= [{} #{}] (get (limits {:app.t/status [:enum "x" "y" "z"]}) "stale"))))
      (testing "values given for the other column it passes with end it"
        (let [kind {:app.t/kind [:enum "zip" "none"]}]
          (is (= [[:app.t/kind :multi-column ["zip"] ["zip"]]] (told kind)))
          (is (not-any? #(= ["zip"] (nth % 2)) (told (assoc kind :app.t/code {:schema [:re "^.+$"] :values ["12345"]})))))))))

(deftest a-check-that-only-orders-its-columns-refuses-nothing
  (with-db
    (doseq [type ["integer" "smallint" "bigint" "numeric(5,2)" "double precision" "date" "timestamptz" "time" "interval" "uuid" "bytea"]]
      (schema! (str "CREATE TABLE t (lo " type " NOT NULL, hi " type " NOT NULL, CONSTRAINT k CHECK (lo < hi));"))
      (is (= {"k" [{} #{}]} (limits {})) type))
    (schema! "CREATE TABLE t (lo integer NOT NULL, mid integer NOT NULL, hi integer NOT NULL, CONSTRAINT k CHECK (lo < mid AND mid < hi),
                              a text[] NOT NULL, b text[] NOT NULL, CONSTRAINT lengths CHECK (cardinality(a) < cardinality(b)));")
    (is (= {"k" [{} #{}] "lengths" [{} #{}]} (limits {})))))

(deftest what-the-values-tried-do-not-tell-is-unknown
  (with-db
    (schema! "CREATE TABLE t (status text, code text, a integer, b integer, c integer, d integer, e integer, f integer, g integer, long text, at point NOT NULL,
                CONSTRAINT other CHECK ((status = 'x' AND code ~ '^z-[0-9]+$') OR (status = 'y' AND code IS NULL)),
                CONSTRAINT alone CHECK (code ~ '^z-[0-9]+$'), CONSTRAINT raises CHECK (10 / a > b), CONSTRAINT many CHECK (num_nonnulls(a, b, c, d, e, f, g) <= 1),
                CONSTRAINT long CHECK (char_length(long) <= 200000), CONSTRAINT unread CHECK (at IS NOT NULL OR a > 0));")
    (is (= {"other" [{} #{:app.t/status :app.t/code}] "alone" [{} #{:app.t/code}] "raises" [{} #{:app.t/a :app.t/b}]
            "many" [{} #{:app.t/a :app.t/b :app.t/c :app.t/d :app.t/e :app.t/f :app.t/g}]
            "long" [{} #{:app.t/long}] "unread" [{} #{:app.t/a :app.t/at}]}
           (limits {})))))

(deftest a-check-that-takes-too-long-is-unknown-and-loses-nothing-else
  (with-db
    (schema! "CREATE TABLE t (a integer CONSTRAINT slow CHECK (pg_sleep(60) IS NULL OR a > 0), b integer CONSTRAINT b CHECK (b > 0), c integer CONSTRAINT c CHECK (c > 0));")
    (exec-sql! (str "ALTER DATABASE " (:dbname *db*) " SET statement_timeout = '2s';"))
    (try (let [r (drift {:app.t/c [:int {:min 0}]})]
           (is (= [0] (:values (first (:drift r)))))
           (is (= {"slow" [nil [:app.t/a]] "b" [[:app.t/b] nil]} (into {} (for [u (:undeclared r)] [(:constraint u) [(keys (:refuses u)) (keys (:unknown u))]])))))
         (finally (exec-sql! (str "ALTER DATABASE " (:dbname *db*) " RESET statement_timeout;"))))))

(deftest a-check-of-no-column-to-ask-is-listed-all-the-same
  (with-db
    (schema! "CREATE DOMAIN small AS integer CONSTRAINT small CHECK (VALUE BETWEEN 1 AND 3); CREATE TABLE t (b small[], CONSTRAINT always CHECK (true), CONSTRAINT whole CHECK (t IS NOT NULL));")
    (is (= {"small" [{} #{:app.t/b}] "always" [nil #{}] "whole" [nil #{}]} (limits {})))))

(deftest a-domains-check-is-told-of-each-column-not-declared
  (with-db
    (schema! "CREATE DOMAIN small AS integer CONSTRAINT small CHECK (VALUE BETWEEN 1 AND 3); CREATE TABLE t (a small, b small);")
    (let [refused [0 -1 -2147483648 2147483647 4 10000 -10000 500000000 -500000000]]
      (is (= {"small" [{:app.t/a refused :app.t/b refused} #{}]} (limits {})))
      (is (= {"small" [{:app.t/b refused} #{}]} (limits {:app.t/a [:int {:min 1 :max 3}]})))
      (is (= {"small" [{:app.t/a refused} #{}]} (limits {:app.t/b [:int {:min 1 :max 3}]}))))))
