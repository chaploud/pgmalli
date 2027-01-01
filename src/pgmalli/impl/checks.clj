(ns pgmalli.impl.checks
  "The CHECKs of a database, and values PostgreSQL and a malli schema judge apart. What a CHECK means is
   PostgreSQL's to say: it evaluates each (resources/pgmalli/judge.sql), and the text of one is only
   searched for values to try."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [malli.core :as m]
            [malli.registry :as mr]
            [pgmalli.impl.accept :as accept]
            [pgmalli.impl.error :as error]
            [pgmalli.impl.files :as files]
            [pgmalli.impl.ir :as ir]
            [pgmalli.impl.json :as json]
            [pgmalli.impl.registry :as registry]))

(defn- run-sql
  "What the script of resource pgmalli/<file> returns of data given, in a read-only transaction."
  [db file given]
  (ir/document db (str "SET TRANSACTION READ ONLY;\nSET LOCAL standard_conforming_strings = on;\nSET LOCAL pgmalli.given TO " (ir/literal (json/write given)) ";\n"
                       (slurp (io/resource (str "pgmalli/" file))))))

(defn- why-not-alone
  "Why a CHECK of pg_constraint's conkey is of no one column, nil where it is of one."
  [key]
  (cond (empty? key) :no-column
        (some neg? key) :system-column
        (some zero? key) :whole-row
        (next key) :multi-column))

(defn- read-check
  "A CHECK as constraints gives it, what else drift needs of it in its metadata."
  [{:keys [table domain columns on constraint sql key relation inherited not_valid not_enforced]}]
  (with-meta
    (cond-> (array-map :columns (if domain (mapv #(keyword (:table %) (:column %)) on) (mapv #(keyword table %) columns))
                       :constraint constraint :sql sql)
      table (assoc :table table)
      domain (assoc :domain domain)
      not_valid (assoc :not-valid true)
      not_enforced (assoc :not-enforced true))
    {:why (if domain nil (why-not-alone key)) :inherited inherited :relation relation
     ;; a view's column and a partition's copy are written through the table's
     :written (set (for [c on :when (:written c)] (keyword (:table c) (:column c))))
     :elements (set (for [c on :when (:element c)] (keyword (:table c) (:column c))))}))

(defn read-database
  "{:columns {:schema.table/column column} :checks [check ...]} of the config's schemas."
  [{:keys [db schemas]}]
  (let [d (run-sql db "checks.sql" schemas)]
    (doseq [s schemas :when (not (some #{s} (:schemas d)))] (ir/no-schema! s (:schemas d)))
    {:columns (into {} (for [c (:columns d)] [(keyword (:table c) (:column c)) c]))
     :checks (mapv read-check (:checks d))}))

(defn own
  "checks without the copies a partition or an inheriting table has of its parent's."
  [checks]
  (into [] (remove (comp :inherited meta)) checks))

;;; values to try: the value as JSON, sent, and the Clojure values an application may hold it as, forms

(defn- kind [{:keys [name builtin category labels]}]
  (cond (= "A" category) :array
        labels :text
        (= "S" category) :text
        (not builtin) :other
        :else (case name
                ("json" "jsonb") :document
                ("int2" "int4" "int8") :integer
                ("numeric" "float4" "float8") :number
                "bool" :boolean
                "date" :date
                :other)))

(defn- text [v]
  (if (#{"java.util.Date" "java.sql.Timestamp"} (.getName (class v)))
    ;; its own str names the JVM's zone, which PostgreSQL may read as another; by an offset a timestamp
    ;; gets the JVM's wall clock, as pgjdbc sends it
    (str (.toOffsetDateTime (.atZone (.toInstant ^java.util.Date v) (java.time.ZoneId/systemDefault))))
    (str v)))

(defn- document [v]
  (cond (map? v) (into {} (map (fn [[k x]] [(accept/json-key-text k) (document x)])) v)
        (coll? v) (mapv document v)
        (keyword? v) (accept/sent-text v)
        (or (nil? v) (boolean? v) (number? v)) v
        :else (text v)))

(defn- sent [kind v]
  (if (or (= :document kind) (coll? v) (boolean? v) (nil? v))
    (document v)
    (if (keyword? v) (accept/sent-text v) (text v))))

(defn- decimal
  "Number n as a BigDecimal, nil for a NaN, an infinity or a Ratio, which has none."
  [n]
  (when-not (or (ratio? n) (and (float? n) (not (Double/isFinite (double n))))) (bigdec n)))

(defn- number-forms [n]
  (when-let [d (decimal n)]
    (cond-> [d (double d)]
      (and (<= Long/MIN_VALUE d Long/MAX_VALUE) (== d (long d))) (conj (long d)))))

(defn- forms
  "v, and what else an application may hold what it is sent as: a text as a keyword, a number as a
   number of another class."
  [kind v]
  (distinct
   (case kind
     :text (let [t (sent kind v)] (cond-> [v t] (and (string? t) (not= "" t)) (conj (keyword t))))
     :number (cond-> [v] (number? v) (into (number-forms v)))
     [v])))

(def ^:private longest
  "The longest text tried: of a CHECK or a schema of a longer one, the length is left out of what is
   tried, as each is sent whole."
  100000)

(defn- subschemas
  "The schemas s combines, an :orn's and a :multi's of their entries; not a map's, of its keys."
  [s]
  (when-not (= :map (m/type s))
    (keep #(cond (m/schema? %) % (and (vector? %) (m/schema? (peek %))) (peek %)) (m/children s))))

(defn- members
  "What schema s lists or bounds a value with (an enum's members, :min, [:> n]'s n), under what it
   combines and refers to."
  [s]
  (loop [[s & more] [s] seen #{} out []]
    (if-not s
      out
      (let [s (m/deref-all s) f (m/form s)]
        (if (seen f)
          (recur more seen out)
          (recur (concat (subschemas s) more) (conj seen f)
                 (cond-> (into out (filter some? (map (or (m/properties s) {}) [:min :max])))
                   (#{:enum := :> :>= :< :<=} (m/type s)) (into (m/children s)))))))))

(defn- numbers-in [sql]
  (for [n (re-seq #"(?<![\w.])-?\d+(?:\.\d+)?(?![\w.])" sql)] (bigdec n)))

(def ^:private quoted-text #"\"(?:[^\"]|\"\")*\"|'((?:[^']|'')*)'")

(defn- texts-in
  "The string literals of an expression, and the elements of one that is an array's ('{a,b}'); a
   quoted name is none, whatever it holds."
  [sql]
  (mapcat (fn [[_ t]]
            (when t
             (let [t (str/replace t "''" "'")]
              (cons t (when (str/starts-with? t "{") (re-seq #"[^{},\"]+" t))))))
          (re-seq quoted-text sql)))

(defn- lengths-in
  "The numbers of an expression outside its quoted texts."
  [sql]
  (numbers-in (str/replace sql quoted-text " ")))

(defn- around [n] [n (dec n) (inc n)])

(def ^:private integer-types
  {"int2" [Short/MIN_VALUE Short/MAX_VALUE] "int4" [Integer/MIN_VALUE Integer/MAX_VALUE] "int8" [Long/MIN_VALUE Long/MAX_VALUE]})

(defn- date [s] (try (java.time.LocalDate/parse s) (catch java.time.format.DateTimeParseException _ nil)))

(defn- takes?
  "Whether schema s takes v; not where a function of its own throws for it."
  [s v]
  (try (m/validate s v) (catch Exception _ false)))

(defn- example
  "A document schema s takes, its required keys alone; ::none for one this makes none of."
  [s]
  (let [s (m/deref-all s)]
    (if (= :map (m/type s))
      (reduce (fn [doc [k props child]]
                (let [v (when-not (:optional props) (example child))]
                  (cond (:optional props) doc (= ::none v) (reduced ::none) :else (assoc doc k v))))
              {} (m/children s))
      (reduce (fn [none v] (if (takes? s v) (reduced v) none))
              ::none (concat (members s) ["a" "" 1 0 true {} [] #{} nil])))))

(defn- documents
  "Documents schema s, of a map, takes or may: its example, and that with each value one of its keys
   lists or is bounded by, and those beside it, one key at a time."
  [s]
  (let [s (m/deref-all s) e (example s)]
    (cond (= :maybe (m/type s)) (documents (first (m/children s)))
          (= ::none e) nil
          (= :map (m/type s)) (cons e (for [[k _ child] (m/children s), v (members child), x (if (number? v) (around v) [v])] (assoc e k x)))
          :else [e])))

(defn- opaque?
  "Whether s holds a regex or a function, of which no value it turns on can be listed."
  [s]
  (loop [[s & more] [s] seen #{}]
    (when s
      (let [s (m/deref-all s) f (m/form s)]
        (cond (seen f) (recur more seen)
              (#{:re :fn} (m/type s)) true
              :else (recur (concat (subschemas s) more) (conj seen f)))))))

(defn- untried
  "Why the values proposed tell too little of schema, nil where they do: give values."
  [kind schema sqls]
  (cond (= :document kind) nil
        (opaque? schema) "the schema holds a regex or a function, whose values pgmalli cannot list"
        (and (= :text kind) (some #(< longest %) (concat (keep decimal (filter number? (members schema))) (mapcat lengths-in sqls))))
        (str "a length past " longest " is not tried")))

(defn- proposed
  "The values to try for a column of this kind: the type's own, schema's, then those the text of its
   CHECKs holds."
  [kind {:keys [name labels]} schema sqls]
  (let [known (members schema)
        numbers (concat (keep decimal (filter number? known)) (mapcat (if (= :text kind) lengths-in numbers-in) sqls))]
    (case kind
      :text (concat labels ["" " " "a" "A" "0"] (remove number? known) (mapcat texts-in sqls)
                    (for [l (distinct (for [n numbers, l (around n) :when (and (<= 0 l longest) (== l (long l)))] (long l)))] (apply str (repeat l "a"))))
      :integer (let [[lo hi] (integer-types name)]
                 (concat [0 1 -1 lo hi] (for [n numbers, i (around n) :when (and (<= lo i hi) (== i (long i)))] (long i))))
      :number (concat [0M 1M -1M 0.5M] (mapcat around numbers))
      :boolean [true false]
      :date (concat [(java.time.LocalDate/of 1970 1 1) (java.time.LocalDate/of 2000 1 1)]
                    (for [d (concat (filter #(instance? java.time.LocalDate %) known) (keep date (mapcat texts-in sqls)))
                          x [d (.minusDays ^java.time.LocalDate d 1) (.plusDays ^java.time.LocalDate d 1)]] x))
      :document (concat (documents schema) [{} [] "a" 1 true])
      [])))

(defn- candidate
  "What schema says of a value sent as s, of the forms fs."
  [schema s fs]
  (let [taken (filter #(takes? schema %) fs)]
    {:sent s :value (if (seq taken) (first taken) (first fs)) :takes (boolean (seq taken))}))

(defn- candidates
  "[{:sent :value :takes :aside}] for a declared column, each once: :value the one schema takes
   (:takes), where it takes one; NULL :aside where the registry, not the schema, says whether the
   column takes it: that a CHECK refuses it tells of the CHECK alone."
  [column {:keys [schema values]} sqls]
  (let [kind (kind column)
        ;; PostgreSQL holds no such character
        nul? (fn [s] (some #(and (string? %) (str/includes? % (str (char 0)))) (tree-seq coll? seq s)))
        by-sent (reduce (fn [[order by] v]
                          (let [s (sent kind v)]
                            [(cond-> order (not (contains? by s)) (conj s)) (update by s (fnil into []) (forms kind v))]))
                        [[] {}] (concat (proposed kind column schema sqls) values [nil]))]
    (for [s (first by-sent) :when (not (nul? s))
          :let [{:keys [takes] :as c} (candidate schema s (get (second by-sent) s))]]
      (assoc c :aside (and (nil? s) (or (:not_null column) (not takes)))))))

;;; what PostgreSQL says of them

(defn- quoted [s] (str "\"" (str/replace s "\"" "\"\"") "\""))

(defn- named
  "[relation column], the names a CHECK's text has for its table and a column of it."
  [check column]
  (if (:domain check) ["d" "value"] [(:relation (meta check)) (:column column)]))

(defn- try-of
  "A CHECK over one column as judge.sql reads it: a FROM of that column alone, by the names the
   CHECK's text has for it."
  [check column values]
  (let [[relation col] (named check column)]
    {:sql (:sql check) :type (:type column) :column col :read-as (case (kind column) :number "number" :text "string" nil)
     :from (str (quoted relation) "(" (quoted col) " " (:type column) ")") :values values}))

(defn- shown [v]
  (let [s (if (instance? java.time.temporal.Temporal v) (str v) (binding [*print-namespace-maps* false] (pr-str v)))]
    (if (< 80 (count s)) (str (subs s 0 40) "... (" (count s) " characters)") s)))

(defn- shown-all [vs] (str/join ", " (map shown vs)))

(defn- names [checks] (str/join ", " (map :constraint checks)))

(defn- finding [column checks data message]
  (merge (array-map :column column) data
         {:checks (mapv #(select-keys % [:constraint :sql]) checks) :message (str column ": " message)}))

(defn- unverified [column checks reason data]
  (finding column checks (assoc data :reason reason)
           (case reason
             :no-check "no CHECK is on the column: one was dropped, or the schema alone holds the rule"
             :multi-column (if-let [refused (:values data)]
                             (str "the schema takes " (shown-all refused) ", which " (names checks) " refuses with every value tried of its other columns:"
                                  " change the one that is wrong, or declare those columns with values it passes with, {:schema ... :values [...]}")
                             (str (names checks) " reads other columns too, which no schema of one column is compared with; a list of choices in it can be a CHECK of its own"))
             :system-column (str (names checks) " reads a system column")
             :not-enforced (str (names checks) " is NOT ENFORCED: PostgreSQL holds no row to it")
             :array (str (names checks) " is on an array: give values to try, {:schema ... :values [...]}")
             :array-element (str (names checks) " is of the domain of the array's elements, which no schema is compared with: declare no schema for the column")
             :values-needed (str (:why data) ": give values to try, {:schema ... :values [...]}")
             :no-candidates (str "of the values tried, none that " (names checks) " " (:missing data) ": give some, {:schema ... :values [...]}")
             :errored (str (names checks) " raises for " (shown-all (:values data)) ": " (:error data)))))

(defn- compare-column
  "{:drift :unverified} of declared column k: checks its CHECKs over it alone, tried its candidates,
   verdicts what PostgreSQL says of each, for each CHECK."
  [k {:keys [schema kind narrower? untried exhausted?]} checks others tried verdicts]
  (let [held (apply mapv (fn [c & vs] ; what the column holds of each, which a CHECK that takes it reads
                           (if-let [h (some :held (filter map? vs))]
                             (let [v (if (= :number kind) (bigdec h) h)] (candidate schema h (forms kind v)))
                             c))
                    tried verdicts)
        verdicts (map (fn [said] (map #(if (:held %) true %) said)) verdicts)
        where (fn [tried f & said] (for [cs (apply map vector tried said) :when (and (not (:aside (first cs))) (apply f cs))] (:value (first cs))))
        by-check
        (for [[check said] (map vector checks verdicts)
              :let [refused (where tried #(and (:takes %1) (false? %2)) said)
                    raised (or (seq (for [[c v] (map vector tried said) :when (and (:takes c) (:error v))] [(:value c) (:error v)]))
                               ;; a type that reads none of them (one the user may not use)
                               (when (every? :type (map second (remove (comp nil? :sent first) (map vector tried said))))
                                 (for [[c v] (map vector tried said) :when (:type v)] [(:value c) (:type v)])))
                    both-take (seq (where held #(and (:takes %1) (some? (:sent %1)) (true? %2)) said))
                    both-refuse (some (fn [[c v]] (and (or (:aside c) (not (:takes c))) (or (false? v) (:error v)))) (map vector tried said))]]
          {:check check :raised raised
           :drift (when (seq refused)
                    (finding k [check] {:refused-by :check :values (vec refused)}
                             (str "the schema takes " (shown-all refused) ", which " (:constraint check)
                                  " refuses, so a write of it fails: change the one that is wrong")))
           :missing (cond exhausted? nil (not both-take) "and the schema both take" (not both-refuse) "and the schema both refuse")})
        beyond (when-not narrower? (seq (apply where held (fn [c & vs] (and (not (:takes c)) (every? true? vs))) verdicts)))]
    {:drift (cond-> (into [] (keep :drift) by-check)
              (and beyond (empty? others))
              (conj (finding k checks {:refused-by :schema :values (vec beyond)}
                                    (str (names checks) " takes " (shown-all beyond) ", which the schema refuses, so a row may hold what does not validate:"
                                         " change the one that is wrong, or declare {:schema ... :narrower? true}"))))
     :unverified (into (if (and beyond (seq others))
                         [(finding k (concat checks others) {:reason :multi-column :values (vec beyond)}
                                   (str (names checks) " takes " (shown-all beyond) ", which the schema refuses, and whether " (names others)
                                        ", which reads other columns too, refuses them no value of one column tells: change the one that is wrong, or declare {:schema ... :narrower? true}"))]
                         [])
                       (for [{:keys [check raised drift missing]} by-check
                            :let [u (cond (seq raised) (unverified k [check] :errored {:values (mapv first raised) :error (second (first raised))})
                                          ;; values only one takes compare the two too
                                          (or drift beyond) nil
                                          untried (unverified k [check] :values-needed {:why untried})
                                          missing (unverified k [check] :no-candidates {:missing missing}))]
                            :when u]
                        u))}))

;;; what the CHECKs no declaration is for refuse

(def ^:private most-combinations
  "The most rows of 100 bytes one CHECK is asked of, fewer of longer ones: PostgreSQL judges so many
   in a second or two. Past it the CHECK's columns are :unknown."
  1000000)

(defn- wide
  "Values far apart, so that a row of starts < ends passes with one of them. Refused, one says nothing
   of its column alone in a CHECK of several, so it is told there only where the CHECK's text has it or
   a number beside it. None is at an integer's range, which a sum of two would leave."
  [kind]
  (case kind
    :integer [10000 -10000 500000000 -500000000]
    :number [2M 3M 1000000000M -2M -3M -1000000000M]
    :date (map #(java.time.LocalDate/of (int %) 1 1) [1800 1900 2100 2200])
    :text ["zy" "zz"]
    :other ["1800-01-01" "1900-01-01" "2100-01-01" "2200-01-01" "00:00" "00:01" "23:58" "23:59" "-200 years" "-100 years" "100 years" "200 years"
            "00000000-0000-0000-0000-000000000000" "00000000-0000-0000-0000-000000000001" "ffffffff-ffff-ffff-ffff-fffffffffffe" "ffffffff-ffff-ffff-ffff-ffffffffffff"]
    :array [[] [1 1] [1 1 1]]
    []))

(defn- of-any-type
  "Values for a column of a type pgmalli proposes none of: texts one type or another reads, which
   PostgreSQL tells, and arrays of one."
  [kind sql]
  (case kind
    :other (concat ["1970-01-01" "2000-01-01" "55555555-5555-5555-5555-555555555555" "77777777-7777-7777-7777-777777777777" "10:00" "11:00" "127.0.0.1"
                    "[1,2)" "[2000-01-01,2000-01-02)" "empty" "1"]
                   (texts-in sql))
    :array (map vector (concat ["a" 0 1] (texts-in sql) (numbers-in sql)))
    nil))

(defn- asked
  "An undeclared check as refusals.sql reads it, with :tried, the candidates of each column; nil for one
   that holds no row, or is not of columns alone. A domain's is asked of one column, for each of it."
  [check columns declarations]
  (let [{:keys [why elements]} (meta check)
        several? (= :multi-column why)
        ks (if (:domain check) (take 1 (remove elements (:columns check))) (:columns check))]
    (when (and (seq ks) (not (:not-enforced check)) (or (nil? why) several?))
      (let [sql (:sql check)
            tried (for [k ks
                        :let [{:keys [not_null name] :as column} (columns k) kind (kind column)
                              declared (when-not (:domain check) (declarations k))
                              sents (fn [vs] (set (map #(sent kind %) vs)))
                              near (sents (concat (texts-in sql) (mapcat around (numbers-in sql))))
                              aside (if several? (reduce disj (sents (wide kind)) near) #{})
                              ends (if several? (reduce disj (sents (integer-types name)) near) #{})
                              d {:schema (:schema declared (m/schema :any)) :values (concat (of-any-type kind sql) (:values declared) (wide kind))}]]
                    (for [{:keys [sent takes] :as c} (candidates column d [sql])
                          :when (not (or (and not_null (nil? sent)) (ends sent)))]
                      (assoc c :told (and takes (not (aside sent))))))]
        {:check check :ks ks :several? several? :tried tried :sql sql
         :relation (first (named check (columns (first ks))))
         :columns (for [[k cs] (map vector ks tried)]
                    {:name (second (named check (columns k))) :type (:type (columns k)) :values (map :sent cs)})}))))

(defn- refusals
  "{:refuses {column [value ...]} :unknown {column why}} of an asked check, by PostgreSQL's verdict on it,
   of the columns not declared; what it refuses of a declared one its schema takes, in the metadata."
  [{:keys [check ks several? tried]} {:keys [error many typed passed]} declarations]
  (let [columns (map (fn [k cs typed passed]
                       (let [cs (vec cs) none? (fn [is] (not-any? #(some? (:sent (cs %))) is)) refused (map cs (remove (set passed) typed))]
                         {:k k :refused (mapv :value (filter :told refused)) :all? (empty? refused) :unread? (none? typed) :stuck? (none? passed)}))
                     ks tried (or typed (repeat nil)) (or passed (repeat nil)))
        unread (some #(when (:unread? %) (:k %)) columns)
        why (fn [{:keys [k refused stuck? all?]}]
              (let [other (some #(when (and (:stuck? %) (not= k (:k %))) (:k %)) columns)]
                (cond error (str "it raises: " error)
                      many (str many " combinations of values are too many to try")
                      unread (str "the type of " unread " reads no value tried")
                      stuck? "it takes no value tried, but NULL where it does"
                      (and all? (not several?)) "it refuses no value tried"
                      (and other (seq refused)) (str "it takes no value tried of " other ", which may be all that refuses " (shown-all refused)))))
        told (for [c columns, k (if (:domain check) (remove declarations (:columns check)) [(:k c)])] [k (why c) (:refused c)])
        {declared true undeclared false} (group-by #(contains? declarations (first %)) told)
        refuses #(into {} (for [[k why refused] % :when (and (not why) (seq refused))] [k refused]))]
    (with-meta {:refuses (refuses undeclared) :unknown (into {} (for [[k why] undeclared :when why] [k why]))}
      {:declared (refuses declared)})))

(defn- limits
  "{check {:refuses :unknown}} of the undeclared checks that hold rows and are of columns alone."
  [db checks columns declarations]
  (let [asks (keep #(asked % columns declarations) checks)
        verdicts (when (seq asks)
                   (run-sql db "refusals.sql" {:most most-combinations :checks (map #(select-keys % [:relation :sql :columns]) asks)}))]
    (into (into {} (for [c checks :when (and (:domain c) (every? (:elements (meta c)) (:columns c)))]
                     [c {:refuses {} :unknown (zipmap (remove declarations (:columns c)) (repeat "it is of the domain of the array's elements, of which no value is tried"))}]))
          (map (fn [a verdict] [(:check a) (refusals a verdict declarations)]) asks verdicts))))

;;; declarations

(def ^:private declaration
  [:map {:closed true} [:schema :any] [:narrower? {:optional true} :boolean] [:values {:optional true} [:sequential :any]]])

(defn- declared
  "declarations as {column {:schema malli-schema :narrower? :values}}, each column one of columns."
  [declarations columns schemas opts]
  (let [fail! (fn [message data] (error/fail! :pgmalli.error/invalid-options (str "declarations: " message) data))
        opts {:registry (mr/composite-registry (or (:registry opts) {}) registry/base)}]
    (when-not (map? declarations)
      (fail! "should be a map, {:schema.table/column schema}" {:given (some-> declarations class .getName)}))
    (into {} (for [[k d] declarations]
               (do (when-not (qualified-keyword? k) (fail! (str (pr-str k) " is no column's keyword, :schema.table/column") {:given k}))
                   (when-not (contains? columns k)
                     (let [meant (registry/column-meant k (keys columns) schemas)]
                       (fail! (str k " names no column of the schemas read: " (str/join ", " schemas) (error/did-you-mean meant))
                              (cond-> {:given k} meant (assoc :did-you-mean [meant])))))
                   (let [d (if (map? d) (error/checked! declaration d :pgmalli.error/invalid-options (str "declarations: " k)) {:schema d})]
                     [k (assoc d :schema (try (m/schema (:schema d) opts)
                                              (catch Exception e
                                                (fail! (str k "'s schema " (pr-str (:schema d)) " is no malli schema: " (ex-message e)) {:given k}))))]))))))

(defn drift [config declarations opts]
  (error/checked! [:map {:closed true} [:registry {:optional true}
                                        [:fn {:error/message "should be a malli registry, or a map of schemas by name"} #(or (nil? %) (map? %) (mr/registry? %))]]]
                  opts)
  (let [config (files/config config)
        {:keys [columns checks]} (read-database config)
        declarations (declared declarations columns (:schemas config) opts)
        alone? #(and (nil? (:why (meta %))) (not (:not-enforced %)))
        on (fn [k] (filter #(some #{k} (:columns %)) checks))
        covered? #(and (alone? %) (seq (:columns %)) (every? declarations (or (seq (:written (meta %))) (:columns %))))
        undeclared (remove covered? (own checks))
        limits (limits (:db config) undeclared columns declarations)
        refused (fn [c k] (get (:declared (meta (limits c))) k))
        plans (for [[k d] (sort-by (comp str key) declarations)
                    :let [column (columns k) kind (kind column)
                          [alone others] ((juxt filter remove) alone? (on k))
                          untriable? #(or (contains? (:elements (meta %)) k) (and (= :array kind) (empty? (:values d))))
                          [arrays judged] ((juxt filter remove) untriable? alone)
                          ;; a document's schema names its keys, which no CHECK does
                          d (cond-> (assoc d :kind kind :exhausted? (boolean (or (:labels column) (= :boolean kind)))) ; each value there is is tried
                              (= :document kind) (assoc :narrower? true)
                              (empty? (:values d)) (assoc :untried (untried kind (:schema d) (map :sql judged))))]]
                {:k k :d d :kind kind :arrays arrays :judged judged :others others
                 :tried (when (seq judged) (candidates column d (map :sql judged)))})
        tries (for [{:keys [k judged tried]} plans, c judged] (try-of c (columns k) (map :sent tried)))
        verdicts (when (seq tries) (run-sql (:db config) "judge.sql" tries))
        results (loop [[{:keys [k d kind arrays judged others tried]} & more :as plans] plans, verdicts verdicts, out []]
                  (if (empty? plans)
                    out
                    (let [[mine rest] (split-at (count judged) verdicts)
                          reason #(or (:why (meta %)) :not-enforced)
                          aside (if (seq judged) (filter #(or (= :system-column (reason %)) (refused % k)) others) others)]
                      (recur more rest
                             (conj out (cond-> (if (seq judged) (compare-column k d judged (filter #(= :multi-column (:why (meta %))) others) tried mine) {})
                                         true (update :unverified into (concat (for [c arrays] (unverified k [c] (if (contains? (:elements (meta c)) k) :array-element :array) {}))
                                                                               (for [c aside :let [values (refused c k)]] (unverified k [c] (reason c) (if values {:values values} {})))))
                                         (and (empty? (on k)) (= :document kind)) (assoc :documents [k])
                                         (and (empty? (on k)) (not= :document kind)) (update :unverified conj (unverified k [] :no-check {}))))))))]
    {:drift (into [] (mapcat :drift) results)
     :unverified (into [] (mapcat :unverified) results)
     :undeclared (vec (for [c undeclared]
                        (merge (assoc c :reason (cond (:why (meta c)) (:why (meta c)) (:not-enforced c) :not-enforced :else :undeclared))
                               (limits c))))
     :documents (into [] (mapcat :documents) results)}))
