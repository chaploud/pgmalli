(ns pgmalli.impl.pgtypes
  "The schema types pgmalli registers for PostgreSQL's own: a bytea of bounded
   length, the bounded numbers (with the ranges the integer types hold), the arrays the
   JDBC driver takes, the values of some classes of one schema (:pg/class), and
   malli.experimental.time's types with an error message each."
  (:require [clojure.string :as str]
            [clojure.test.check.generators :as gen]
            [malli.core :as m]
            [malli.experimental.time :as time]
            [pgmalli.impl.accept :as accept]
            [pgmalli.impl.error :as error]
            [pgmalli.impl.json :as json]
            [pgmalli.impl.shape :as shape]
            [pgmalli.impl.types :as types]))

;; PostgreSQL counts and slices strings by character (code point), Java by UTF-16 unit
(defn char-length
  "The length of v as PostgreSQL counts it: a string's in code points."
  [v]
  (if (string? v) (.codePointCount ^String v 0 (count v)) (count v)))

(defn char-value?
  "Whether string s is a value of PostgreSQL's \"char\", one byte: none, one ASCII character, or
   the \\ooo its output writes another byte as (which its input reads back); a longer one, or a
   character of more bytes (é), it cuts to its first byte without a word."
  [s]
  (boolean (or (re-matches #"[\x00-\x7F]?" s) (re-matches #"\\[0-3][0-7]{2}" s))))

(def string-schema
  ":string with :min and :max counting characters (code points), as PostgreSQL's length does,
   where malli's counts UTF-16 units. A bit string (:pg/type bit or bit varying) holds 0s and 1s
   alone, one of :pg/one-byte (a \"char\"'s, a bound a comparison drops) one byte (char-value?)."
  (m/-simple-schema
   {:type :string :pred string?
    :type-properties {:error/fn (fn [{:keys [schema value]} _]
                                  (when (and (string? value) (:pg/one-byte (m/properties schema)))
                                    "should be one byte: an ASCII character, or \\ooo"))}
    :property-pred (fn [props]
                     (let [bounds ((m/-min-max-pred char-length) props)]
                       (cond (#{:bits :max-bits} (:typmod (types/entry (shape/type-name props))))
                             (fn [s] (boolean (and (re-matches #"[01]*" s) (or (nil? bounds) (bounds s)))))
                             (:pg/one-byte props) char-value?
                             :else bounds)))}))

(defn real-number?
  "Whether number n (a Long, a BigDecimal ...) converts to a real: single precision neither
   overflows to infinity, but from one, nor underflows to zero, where PostgreSQL rejects the value."
  [n]
  (let [d (double n) f (unchecked-float d)]
    (not (or (and (Float/isInfinite f) (not (and (float? n) (Double/isInfinite d)))) (and (zero? f) (not (zero? n)))))))

(def double-schema
  ":double, a real (:pg/type) within single precision's range: PostgreSQL rejects a value that
   overflows it or underflows to zero."
  (m/-simple-schema
   {:type :double :pred #(or (double? %) (instance? Float %))
    :property-pred (fn [props]
                     (let [bounds ((m/-min-max-pred nil) props)]
                       (if (types/single-precision? (shape/type-name props))
                         (fn [d] (and (real-number? d) (or (nil? bounds) (bounds d))))
                         bounds)))}))

(def ^:private bytes-schema
  "[:pg/bytes {:min n :max n}]: a byte array of bounded length, generated as such (malli's bytes?
   has no length)."
  (m/-simple-schema
   {:type :pg/bytes
    :compile (fn [{:keys [min max]} _ _]
               {:pred (fn [v] (and (bytes? v) (<= (or min 0) (alength ^bytes v) (or max Integer/MAX_VALUE))))
                :type-properties {:error/message (str "bytes, " (or min 0) " to " (or max "any") " of them")
                                  :gen/gen (gen/fmap byte-array (gen/vector gen/byte (or min 0) (or max (+ (or min 0) 16))))}
                :min 0 :max 0})}))

(defn- nested?
  "Whether x is an array's dimension: a sequential but a document jsonb marks."
  [x]
  (and (sequential? x) (not (accept/jsonb? x))))

(defn- dimensions
  "The lengths of the dimensions of x, [] of an element; ::ragged where the arrays of one
   dimension are not all of one shape, which PostgreSQL's array input refuses, or an element is
   a set, whose order no dimension has."
  [x]
  (cond
    (set? x) ::ragged
    (not (nested? x)) []
    (not-any? #(or (set? %) (nested? %)) x) [(count x)]
    :else
    (let [ds (distinct (map dimensions x))]
      (cond (empty? ds) [0]
            (or (next ds) (= ::ragged (first ds))) ::ragged
            :else (into [(count x)] (first ds))))))

(defn- elements
  "The elements of array v, a sequential's or a set's; of a sequential of sequentials (a
   multi-dimensional array) its innermost ones; nil where its dimensions are ragged."
  [v]
  (when-not (= ::ragged (dimensions (if (set? v) (vec v) v)))
    (letfn [(innermost [v] (if (some nested? v) (into [] (mapcat innermost) v) v))]
      (innermost v))))

(def ^:private array-schema
  "[:pg/array t]: an array argument: a vector or a seq of t's (of vectors, all as long, a
   multi-dimensional one: PostgreSQL's array types tell no dimensions), which the one sending
   sends as an array literal's text; under {:pg/set true}, where no order is seen, a set too."
  (m/-simple-schema
   {:type :pg/array
    :compile (fn [{sets? :pg/set} [child] options]
               (let [valid? (m/validator child options)]
                 {:pred (fn [v] (boolean (and (or (vector? v) (seq? v) (and sets? (set? v))) (not (accept/jsonb? v))
                                              (some->> (elements v) (every? valid?)))))
                  :type-properties {:error/message (if sets? "should be a vector, a seq or a set of its elements" "should be a vector or a seq of its elements")}
                  :min 1 :max 1}))}))

(def int-ranges
  "The range each integer type pgmalli registers holds."
  (into {} (for [e (vals types/types) :when (and (:range e) (qualified-keyword? (:schema e)) (= "pg" (namespace (:schema e))))] [(:schema e) (:range e)])))

(defn- bounded-int
  "A schema type for an integer type of PostgreSQL: its range, narrowed by :min and :max
   properties (a shape's), generated within :gen/min and :gen/max when given."
  [type]
  (let [[lo hi] (int-ranges type)]
    (m/-simple-schema
     {:type type
      :compile (fn [{:keys [min max] gen-min :gen/min gen-max :gen/max} _ _]
                 (let [lo (clojure.core/max lo (or min lo)) hi (clojure.core/min hi (or max hi))]
                   {:pred (fn [v] (and (int? v) (<= lo v hi)))
                    ;; bounds that contradict each other leave no value, none generated
                    :type-properties (cond-> {:error/message (if (<= lo hi) (str "should be an integer between " lo " and " hi) "no integer fits: its bounds contradict each other")}
                                       (<= lo hi) (assoc :gen/gen (gen/large-integer* {:min (clojure.core/max lo (or gen-min lo)) :max (clojure.core/min hi (or gen-max hi))})))
                    :min 0 :max 0}))})))

(def smallint-schema (bounded-int :pg/smallint))

(def integer-schema (bounded-int :pg/integer))

(def re-schema
  "[:re re] as malli's, except a value java.util.regex runs out of the caller's stack on (it
   recurses once per character for a pattern such as ^([a-z0-9]|-)+$) is refused, never let
   through, where malli's throws StackOverflowError. No larger stack: a JVM unwinding an overflow
   of compiled frames takes native memory in proportion to the stack, which it keeps."
  (m/-simple-schema
   {:type :re
    :to-ast m/-to-value-ast
    :compile (fn [_ [re] _]
               (let [p (re-pattern re)]
                 {:pred (fn [x] (and (instance? CharSequence x)
                                     (try (some? (re-find p x)) (catch StackOverflowError _ false))))
                  :min 1 :max 1}))}))

(defn class-values
  "The values of accept/values of the classes names (\"java.lang.Integer\" ...), which a
   [:pg/class ...] generates; none of a class pgmalli has no value of (java.sql.SQLXML)."
  [names]
  (let [cs (set names)] (keep (fn [[c v]] (when (cs (.getName ^Class c)) v)) accept/values)))

(def ^:private class-schema
  "[:pg/class \"java.lang.Integer\" ...]: a value of one of the classes named, where the classes
   of one schema (:int, a Long's and an Integer's) go as types PostgreSQL takes apart."
  (m/-simple-schema
   {:type :pg/class
    :compile (fn [_ names _]
               (let [cs (set names)]
                 {:pred (fn [v] (contains? cs (some-> v class .getName)))
                  :type-properties (cond-> {:error/message (str "should be one of " (str/join ", " names))}
                                     (seq (class-values names)) (assoc :gen/gen (gen/elements (class-values names))))
                  :min 1 :max Long/MAX_VALUE}))}))

;; schema types of the predicates an argument's type holds a value to, data alone, so that a
;; type printed reads back equal (an application keys a cache by it)

(defn instance-named?
  "Whether x is an instance of the class named n: its class's, a superclass's or an interface's,
   by name (pgjdbc's PGobject need not be loaded)."
  [n x]
  (boolean (and (some? x) (some #(= n (.getName ^Class %)) (cons (class x) (supers (class x)))))))

(def ^:private instance-schema
  "[:pg/instance {:pg/class n}]: an instance of the class named n (instance-named?); under
   {:pg/of t}, a PGobject of type t, which a String is not."
  (m/-simple-schema
   {:type :pg/instance
    :compile (fn [{n :pg/class t :pg/of} _ _]
               {:pred #(instance-named? n %)
                :type-properties {:error/fn (fn [{:keys [value]} _]
                                              (if t
                                                (str "should be a PGobject of type " (types/typname t)
                                                     (when (string? value) (str " (a String goes as varchar, which " t " does not take)")))
                                                (str "should be " (error/named n))))}
                :min 0 :max 0})}))

(defn one-key-per-column?
  "Whether document m holds no column's key both as a keyword and as a string."
  [m]
  (not-any? #(and (keyword? %) (contains? m (name %))) (keys m)))

(def ^:private predicates
  "The predicates of [:pg/is {:pg/pred k}], by k."
  {:jsonb-marked accept/jsonb?
   :real-number #(and (number? %) (real-number? %))
   :nan-or-infinite #(and (double? %) (or (Double/isNaN %) (Double/isInfinite %)))
   :one-key-per-column #(and (map? %) (one-key-per-column? %))
   :scale-0 #(and (decimal? %) (zero? (.scale ^java.math.BigDecimal %)))
   ;; a String's, a keyword's text json's input reads
   :json-text #(when-let [s (cond (string? %) % (keyword? %) (accept/sent-text %))]
                 (try (json/parse s) true (catch Exception _ false)))
   :none (constantly false)})

(def ^:private is-schema
  "[:pg/is {:pg/pred k}]: a value predicates' k takes; its message the :error/message given. A
   NaN, which equals nothing, is generated here, as no value of a form can be."
  (m/-simple-schema
   {:type :pg/is
    :compile (fn [{k :pg/pred} _ _]
               {:pred (or (predicates k) (throw (ex-info (str "no predicate " k) {:pred k})))
                :type-properties (cond-> {} (= :nan-or-infinite k) (assoc :gen/gen (gen/return ##NaN)))
                :min 0 :max 0})}))

(defn- rounded
  "BigDecimal d to scale s, half away from zero as PostgreSQL rounds a numeric; its zeros of a great
   exponent (1e999999999M, 1e-999999999M) not written out."
  [^java.math.BigDecimal d s]
  (cond (<= (.scale d) s) d
        (neg? (+ (- (.precision d) (.scale d)) s)) 0M
        :else (.setScale d (int s) java.math.RoundingMode/HALF_UP)))

(defn- column-value
  "Value v as a column of :pg/type t (\"x[]\" an array), of :pg/scale where it is rounded to one, holds
   it once written, in the class the one reading reads: a keyword its text, a number the type's; v
   itself where pgmalli does not tell."
  [{t :pg/type s :pg/scale :as column} v]
  (cond (or (sequential? v) (and (types/element t) (some-> v class .isArray)))
        (mapv #(column-value (if (sequential? %) column (update column :pg/type (fn [t] (or (types/element t) t)))) %) v)
        (keyword? v) (accept/sent-text v)
        (and (char? v) (accept/string-type? t)) (str v)
        (not (number? v)) v
        (and (float? v) (or (Double/isNaN (double v)) (Double/isInfinite (double v)))) (double v)
        ;; a double's half to even
        (accept/integer-type? t) (let [d (rounded (bigdec (if (float? v) (Math/rint (double v)) v)) 0)]
                                   (if (< 20 (- (.precision d) (.scale d)))
                                     v
                                     (let [n (bigint d)] (if (<= Long/MIN_VALUE n Long/MAX_VALUE) (long n) n))))
        (= "numeric" t) (cond-> (bigdec v) s (rounded s))
        (types/single-precision? t) (double (float v))
        (accept/number-type? t) (double v)
        :else v))

(defn- leaves
  "x, or a sequential x of any depth, with f of each of its values but nil."
  [f x]
  (if (sequential? x) (mapv #(leaves f %) x) (some-> x f)))

(defn- beside
  "[f ...], f of a number of class as giving another near it, where a shape of bounds takes one."
  [as & steps]
  (for [d steps] (fn [n] (if (and (decimal? n) (< 100 (abs (.scale ^java.math.BigDecimal n)))) n (as (+' n d))))))

(defn- classes
  "What a text or a number of a column may be written as in a shape: [f g ...], f of a value read
   giving it in the class, identity where column-value gives it so, nil for one the class has none
   of; each g of that one giving another of the class, which tells whether a shape takes any: near
   it, or one no shape lists by chance. The class a column of type t is read in, labels? its
   enum's, is first."
  [t labels?]
  (let [texts [identity (constantly "pgmalli probe") (constantly "~~") #(apply str (repeat (count %) "x"))]
        keywords [keyword (constantly :pgmalli-probe) (constantly :-)]
        numbers (fn [f as & near] (into [f (constantly (as 7919)) (constantly (as -7919)) (constantly (as 0.125M))] (apply beside as near)))
        longs (numbers #(when (and (< -1e18 (double %) 1e18) (== % (long %))) (long %)) unchecked-long 1 -1)
        doubles (numbers double double 1 -1 0.01 -0.01)
        floats (numbers float float 1 -1 0.01 -0.01)
        decimals (numbers #(when (Double/isFinite (double %)) (bigdec %)) bigdec 1M -1M 0.01M -0.01M)
        t (or (types/element t) t)]
    (cond (accept/integer-type? t) [(assoc longs 0 identity) decimals doubles]
          (= "numeric" t) [(assoc decimals 0 identity) longs doubles]
          (types/single-precision? t) [floats doubles decimals longs]
          (accept/number-type? t) [(assoc doubles 0 identity) decimals longs]
          labels? [keywords texts]
          :else [texts keywords])))

(def ^:private written-as-schema
  "[:pg/written-as {:pg/type t} own s]: a value s takes as a column of type t holds it
   (column-value), in the class the column is read in; where s takes none of that class (a keyword
   listed for a text column, a long for a numeric one), in the first it takes. One that is then no
   value of own, the column's own schema (an Instant, a string its input reads), passes: pgmalli
   tells not what the column holds. Each innermost row of a multi-dimensional array is taken as an
   array."
  (m/-simple-schema
   {:type :pg/written-as
    :compile (fn [column [own s] options]
               (let [own? (m/validator own options)
                     valid? (m/validator s options)
                     classes (classes (:pg/type column) (= :enum (m/type (m/schema own options))))
                     classed? #(or (string? %) (number? %))
                     takes? (fn [x]
                              (loop [[[as & others] & more] classes]
                                (let [same? (identical? identity as)
                                      v (if same? x (leaves #(if (classed? %) (as %) %) x))]
                                  (cond (valid? v) (or same? (= (leaves some? v) (leaves some? x)))
                                        (or (empty? more) (some (fn [g] (valid? (leaves #(if (or (classed? %) (keyword? %)) (g %) %) v))) others)) false
                                        :else (recur more)))))
                     holds? (fn holds? [x] (if (and (sequential? x) (some sequential? x))
                                             (every? holds? (remove nil? x))
                                             (or (not (own? x)) (takes? x))))]
                 {:pred (fn [v] (holds? (column-value column v)))
                  :type-properties {:error/message (str "should be a value of the column's shape, " (pr-str (m/form s options)))}
                  :min 2 :max 2}))}))

(def ^:private whole-schema
  "[:pg/whole {:pg/class n :min lo :max hi}]: a whole number of the class named n (a BigInt, a
   BigInteger, a BigDecimal of scale 0) from lo to hi, generated so."
  (m/-simple-schema
   {:type :pg/whole
    :compile (fn [{n :pg/class lo :min hi :max} _ _]
               (let [of ({"clojure.lang.BigInt" bigint "java.math.BigInteger" biginteger "java.math.BigDecimal" bigdec} n)]
                 {:pred #(and (instance-named? n %) (or (not (decimal? %)) (zero? (.scale ^java.math.BigDecimal %)))
                              (<= lo % hi))
                  :type-properties {:error/message (str "should be " (error/named n) " from " lo " to " hi
                                                        (when (= "java.math.BigDecimal" n) ", of scale 0 (1M), which sql/format's :inline writes as an integer"))
                                    :gen/gen (gen/fmap of (gen/large-integer* {:min lo :max hi}))}
                  :min 0 :max 0}))}))

(defn- with-message
  "Schema type t as it is, with an :error/message: malli.error has none of malli.experimental.time's,
   which me/humanize then calls an unknown error."
  [t message]
  (m/-simple-schema
   {:type (m/-type t)
    :type-properties (assoc (m/-type-properties t) :error/message message)
    :compile (fn [props children opts] {:pred (m/validator (m/-into-schema t props children opts))})}))

(def time-schemas
  "malli.experimental.time's types, each with a message naming its class (\"should be a
   java.time.LocalDate\")."
  (into {} (for [[k t] (time/schemas)]
             [k (with-message t (str "should be a java.time." (str/join (map str/capitalize (str/split (name k) #"-")))))])))

(def schemas
  "The schema types pgmalli registers, by name."
  (merge time-schemas
         {:re re-schema :string string-schema :double double-schema :pg/bytes bytes-schema
          :pg/smallint smallint-schema :pg/integer integer-schema :pg/array array-schema
          :pg/class class-schema :pg/instance instance-schema :pg/is is-schema
          :pg/written-as written-as-schema :pg/whole whole-schema}))
