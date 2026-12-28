(ns pgmalli.impl.resolve
  "The type PostgreSQL resolves an expression to, over pg_catalog as pgmalli.impl.types/catalog
   holds it: the common type of UNION, CASE and the like (select_common_type, docs 10.5), a
   function call (10.3) and an operator (10.2), polymorphic types bound as docs 38.2.5 says.

   A type is a name as format_type prints it (\"x[]\" for an array), [:enum name] for an enum
   type, :unknown for an untyped literal or NULL, and, where pgmalli.impl.query asks what a call
   takes, :free for a parameter of any type. A domain is passed as its base type. nil means
   PostgreSQL may refuse it, or resolve it otherwise in one of the versions the catalog holds."
  (:require [pgmalli.impl.types :as types]))

(def ^:private element-family #{"anyelement" "anyarray" "anynonarray" "anyenum" "anyrange" "anymultirange"})
(def ^:private compatible-family #{"anycompatible" "anycompatiblearray" "anycompatiblenonarray" "anycompatiblerange" "anycompatiblemultirange"})
(def ^:private polymorphic (into element-family compatible-family))

(defn unbound?
  "Whether t is no type yet: an untyped literal or NULL (:unknown), a parameter (:free)."
  [t] (contains? #{:unknown :free} t))

(defn- coerces?
  "can_coerce_type: whether PostgreSQL takes a value of type in where decl goes, implicitly;
   a polymorphic decl as far as the type alone tells."
  [in decl]
  (or (unbound? in) (= in decl) (= "\"any\"" decl) (contains? polymorphic decl)
      (and (string? in) (string? decl) (types/implicit? in decl))))

(defn common-type
  "select_common_type of types ts: the first known type, replaced by a later one of its category
   it converts to implicitly and not back, unless it is the category's preferred type; text for
   none known; nil where the categories differ or a type does not convert to the result."
  [ts]
  (let [known (remove unbound? ts)]
    (if (empty? known)
      "text"
      (let [t (reduce (fn [p n]
                        (cond (= p n) p
                              (not (and (types/category p) (= (types/category p) (types/category n)))) (reduced nil)
                              (and (not (types/preferred? p)) (coerces? p n) (not (coerces? n p))) n
                              :else p))
                      (first known) (rest known))]
        (when (and t (every? #(coerces? % t) ts)) t)))))

(defn- range-of [m] (some (fn [[r {mr :multirange}]] (when (= m mr) r)) (:ranges @types/catalog)))

(defn- alike? [xs] (or (empty? xs) (apply = xs)))

(defn- bind
  "check_generic_type_consistency: {:elem :array :range :multirange :compat :compat-range} the
   polymorphic decls bind for ins, {} with none; nil where ins are not consistent."
  [decls ins]
  (let [pairs (remove (comp unbound? second) (map vector decls ins))
        of (fn [& ds] (for [[d in] pairs :when (some #{d} ds)] in))
        ranges (:ranges @types/catalog)
        subtype #(get-in ranges [% :subtype])
        arrays (of "anyarray") rs (concat (of "anyrange") (map range-of (of "anymultirange")))
        elems (concat (of "anyelement" "anynonarray" "anyenum") (map types/element arrays) (map subtype rs))
        c-arrays (of "anycompatiblearray")
        c-rs (concat (of "anycompatiblerange") (map range-of (of "anycompatiblemultirange")))
        cs (concat (of "anycompatible" "anycompatiblenonarray") (map types/element c-arrays))
        elem (first elems)
        c-range (first c-rs)
        compat (if c-range
                 (when (every? #(coerces? % (subtype c-range)) cs) (subtype c-range))
                 (when (seq cs) (common-type cs)))]
    (when (and (every? some? elems) (alike? elems)
               (every? some? rs) (alike? rs)
               (every? some? c-rs) (alike? c-rs)
               (or (empty? cs) (some? compat))
               (not (and elem (some #{"anynonarray"} decls) (types/element elem)))
               (not (and elem (some #{"anyenum"} decls) (not= "E" (types/category elem))))
               (not (and compat (some #{"anycompatiblenonarray"} decls) (types/element compat))))
      (cond-> {}
        elem (assoc :elem elem :array (or (first arrays) (types/array-of elem)))
        (first rs) (assoc :range (first rs))
        (seq (of "anymultirange")) (assoc :multirange (first (of "anymultirange")))
        compat (assoc :compat compat)
        c-range (assoc :compat-range c-range)))))

(defn- bound
  "The type decl is under bindings b; nil for a polymorphic one they leave open."
  [decl b]
  (let [multirange #(get-in @types/catalog [:ranges % :multirange])]
    (case decl
      ("anyelement" "anynonarray" "anyenum") (:elem b)
      "anyarray" (:array b)
      "anyrange" (:range b)
      "anymultirange" (or (:multirange b) (some-> (:range b) multirange))
      ("anycompatible" "anycompatiblenonarray") (:compat b)
      "anycompatiblearray" (some-> (:compat b) types/array-of)
      "anycompatiblerange" (:compat-range b)
      "anycompatiblemultirange" (some-> (:compat-range b) multirange)
      decl)))

(defn- forms
  "The argument lists an overload takes n arguments as: its own, without the last arguments it
   has defaults for, a variadic one with its last argument given as one or more elements."
  [{:keys [args variadic defaults]} n]
  (let [k (count args)]
    (cond variadic (when (>= n k)
                     (let [l (last args)
                           e (cond (= "\"any\"" l) l (= "anyarray" l) "anyelement" (= "anycompatiblearray" l) "anycompatible" :else (types/element l))]
                       [(vec (concat (butlast args) (repeat (- n (dec k)) e)))]))
          (= n k) [args]
          (<= (- k (or defaults 0)) n k) [(subvec args 0 n)])))

(defn candidates
  "{:decls [type ...] :overload o} of overloads (in search path order) for n arguments; of two
   with one argument list, the one of the schema earlier on the path (docs 10.3 step 1), of one
   schema a variadic one gives way to another, and two others are ambiguous (:ambiguous)."
  [overloads n]
  (for [[decls os] (group-by first (for [o overloads, f (forms o n)] [f o]))
        :let [os (map second os)
              os (filter #(= (:schema (first os)) (:schema %)) os)
              plain (remove :variadic os)
              o (cond (= 1 (count os)) (first os) (= 1 (count plain)) (first plain))]]
    (if o {:decls decls :overload o} {:decls decls :overload (first os) :ambiguous true})))

(defn- doubtful?
  "Whether pgmalli cannot tell if candidate c, of a schema's own, takes ins: it declares a type
   the catalog has no category of (a composite type, an extension's) where an argument is of
   another type, which a cast the catalog does not hold may convert."
  [{:keys [decls overload]} ins]
  (boolean (and (not (contains? #{nil "pg_catalog"} (:schema overload)))
                (some (fn [[d in]] (and (string? d) (nil? (types/category d)) (not (unbound? in)) (not= d in))) (map vector decls ins)))))

(defn- viable? [{:keys [decls]} ins]
  (and (every? true? (map coerces? ins decls)) (some? (bind decls ins))))

(defn- most
  "The candidates scoring highest by f."
  [f cs]
  (let [scored (map (juxt f identity) cs)
        top (apply max (map first scored))]
    (for [[s c] scored :when (= s top)] c)))

(defn- select
  "func_select_candidate: one of several viable candidates, as PostgreSQL chooses for ins; nil
   where it finds them ambiguous."
  [cs ins]
  (let [one #(when (= 1 (count %)) (first %))
        known (keep-indexed (fn [i t] (when-not (unbound? t) i)) ins)
        unknown (keep-indexed (fn [i t] (when (unbound? t) i)) ins)
        cs (most (fn [{:keys [decls]}] (count (filter #(= (nth ins %) (nth decls %)) known))) cs)
        cs (if (one cs) cs
               (most (fn [{:keys [decls]}]
                       (count (filter #(let [d (nth decls %) in (nth ins %)]
                                         (or (= in d) (and (types/preferred? d) (= (types/category in) (types/category d)))))
                                      known)))
                     cs))
        ;; an unknown argument: the string category where a candidate takes one there, else the one
        ;; category all take, and its preferred type where one takes it
        slots (when (and (not (one cs)) (seq unknown))
                (reduce (fn [acc i]
                          (let [cats (map #(types/category (nth (:decls %) i)) cs)
                                c (cond (some #{"S"} cats) "S" (apply = cats) (first cats))]
                            (if c
                              (assoc acc i [c (boolean (some #(and (= c (types/category (nth (:decls %) i))) (types/preferred? (nth (:decls %) i))) cs))])
                              (reduced nil))))
                        {} unknown))
        cs (if slots
             (or (seq (filter (fn [{:keys [decls]}]
                                (every? (fn [[i [c pref?]]] (let [d (nth decls i)] (and (= c (types/category d)) (or (not pref?) (types/preferred? d)))))
                                        slots))
                              cs))
                 cs)
             cs)
        ;; known arguments of one type: the unknown ones taken as of it too
        same (distinct (map #(nth ins %) known))]
    (or (one cs)
        (when (and (seq unknown) (= 1 (count same)))
          (let [as (vec (repeat (count ins) (first same)))]
            (one (filter #(viable? % as) cs)))))))

(defn- exact-matches
  "How many of ins' known arguments candidate c declares as they are (docs 10.3 step 4.c)."
  [{:keys [decls]} ins]
  (count (filter (fn [[d in]] (and (not (unbound? in)) (= d in))) (map vector decls ins))))

(defn- judged
  "The viable candidates of cs for ins that are not doubtful."
  [cs ins]
  (filter #(viable? % ins) (remove #(doubtful? % ins) cs)))

(defn- in-doubt?
  "Whether a doubtful candidate of cs may be the one PostgreSQL calls for ins: one matching as
   many known arguments exactly as the best viable other does; one matching fewer loses at step
   4.c, whatever casts make it viable."
  [cs ins]
  (let [ds (filter #(doubtful? % ins) cs)
        best (reduce max -1 (map #(exact-matches % ins) (judged cs ins)))]
    (boolean (some #(>= (exact-matches % ins) best) ds))))

(defn- contenders
  "The viable candidates of cs for ins pgmalli can judge (doubtful ones that lose at step 4.c
   left out); nil where a doubtful one may be the one called."
  [cs ins]
  (when-not (in-doubt? cs ins)
    (judged cs ins)))

(defn- chosen
  "The candidate PostgreSQL calls for ins among overloads (of one version): an exact match, the
   one viable candidate, or select's choice; for an operator of one unknown argument of two, an
   exact match taking it as the other's type."
  [overloads ins operator?]
  (let [cs (candidates overloads (count ins))
        exact-ins (if (and operator? (= 2 (count ins)) (= 1 (count (filter #{:unknown} ins))))
                    (let [t (first (remove #{:unknown} ins))] (mapv #(if (= :unknown %) t %) ins))
                    ins)
        exact (when (not-any? unbound? exact-ins) (some #(when (= exact-ins (:decls %)) %) cs))]
    (or exact
        (when-let [vs (contenders cs ins)]
          (if (next vs) (select vs ins) (first vs))))))

(defn- outcome
  "{:result type :args [type ...] :overload o} of candidate c for ins, :args the types its
   arguments are taken as, polymorphic ones bound; nil where it is ambiguous or its result type
   is left open."
  [c ins]
  (when (and c (not (:ambiguous c)))
    (let [b (bind (:decls c) ins)]
      (when-let [r (bound (:result (:overload c)) b)]
        {:result r :args (mapv #(bound % b) (:decls c)) :overload (dissoc (:overload c) :in)}))))

(defn of-version
  "The overloads of os that version v has, as of it alone (without :in, :pgmalli/versions [v])."
  [os v]
  (with-meta (vec (for [o os :when (or (nil? (:in o)) (some #{v} (:in o)))] (dissoc o :in)))
    {:pgmalli/versions [v]}))

(defn- in-every-version
  "(f overloads) of each version's overloads and casts, where all agree; nil otherwise. The
   versions are the overloads' :pgmalli/versions metadata (a registry's), else every one the
   catalog holds."
  [overloads f]
  (let [rs (mapv (fn [v] (binding [types/*versions* [v]] (f (of-version overloads v))))
                 (or (:pgmalli/versions (meta overloads)) (:versions @types/catalog)))]
    (when (apply = rs) (first rs))))

(defn overloads
  "The overloads of a function (kind :functions) or operator (:operators) n: pg_catalog's; or
   those a call reaches along path, schema names in search path order, pg_catalog's where it
   holds \"pg_catalog\" and another schema's (own schema kind n), each with the :schema it is
   in."
  ([kind n] (get-in @types/catalog [kind n]))
  ([kind n own path]
   (for [s path, o (if (= "pg_catalog" s) (overloads kind n) (own s kind n))]
     (assoc o :schema s))))

(defn type-name?
  "Whether n names a type of pg_catalog."
  [n]
  (boolean (or (types/entry n) (get-in @types/catalog [:types n]))))

(defn call
  "{:result type :args [type ...] :overload o} (outcome) of calling function or operator n (kind
   :functions or :operators) with arguments of types ins, among the overloads os it reaches; nil
   where PostgreSQL refuses it, finds it ambiguous, or one of the versions resolves it otherwise.
   With a :free argument, the result every candidate it may resolve to agrees on."
  [kind n ins os]
  (let [operator? (= :operators kind)]
    (when (and (seq os) (every? some? ins))
      (in-every-version
       os
       (fn [os]
         (if (some #{:free} ins)
           (let [cs (candidates os (count ins))
                 rs (distinct (map #(outcome % ins) (contenders cs ins)))]
             (when (= 1 (count rs)) (first rs)))
           (let [c (chosen os ins operator?)]
             ;; f(x) of a type's name f, no f taking x as it is, is a cast to the type
             (when-not (and (not operator?) (= 1 (count ins)) (type-name? n) (not= ins (:decls c)))
               (outcome c ins)))))))))

(defn fixed-result
  "{:result type :non-null bool :schema s} of calling function or operator n with k arguments of
   types not told, among the overloads os it reaches: the result type every overload taking k
   arguments gives, where that is no polymorphic type (docs 38.2.5) nor record and every version agrees;
   nil otherwise. :non-null where each of them is never NULL, :schema where they are all of s."
  [k os]
  (when (seq os)
    (in-every-version
     os
     (fn [os]
       (let [cs (candidates os k)
             rs (distinct (map (comp :result :overload) cs))]
         (when (and (= 1 (count rs)) (string? (first rs)) (not (polymorphic (first rs))) (not= "record" (first rs)))
           (cond-> {:result (first rs) :non-null (every? (comp :non-null :overload) cs)}
             (apply = (map (comp :schema :overload) cs)) (assoc :schema (:schema (:overload (first cs)))))))))))

(defn any-range?
  "Whether t is the pseudotype of any range or multirange, whose value a PGobject alone is."
  [t]
  (contains? #{"anyrange" "anymultirange"} t))

(defn argument-types
  "The types a parameter at position i of a call with arguments of types ins (as call takes
   them, :free there) among overloads os may be resolved to: the one each candidate it may
   resolve to takes there (an enum type [:enum name]), as a value of a type of its own picks one;
   \"anyrange\" or \"anymultirange\" one a function (kind) leaves open beside a type (lower's text
   and anyrange; an operator's is told by its value); nil where one is polymorphic otherwise,
   \"any\" or not told."
  [kind ins i os]
  (when (and (seq os) (every? some? ins))
    (in-every-version
     os
     (fn [os]
       (let [cs (candidates os (count ins))
             ts (distinct (for [c (contenders cs ins)]
                            (when-not (:ambiguous c) (let [d (nth (:decls c) i)] (or (bound d (bind (:decls c) ins)) (when (and (= :functions kind) (any-range? d)) d))))))]
         (when (and (not-every? any-range? ts)
                    (every? #(or (vector? %) (any-range? %) (and (string? %) (not (polymorphic %)) (not= "\"any\"" %))) ts))
           (set ts)))))))

(defn untyped-refused?
  "Whether PostgreSQL refuses a parameter sent untyped at position i of a call of a function or
   operator (kind) with arguments of types ins (as call takes them, :free there) among overloads
   os, in every version: the candidate it calls for an untyped value there declares \"any\"
   there, whose type it takes from the value alone (could not determine data type of
   parameter), or a polymorphic type the other arguments leave unbound (cardinality(?): could
   not determine polymorphic type); or none of the candidates of that many arguments, or several,
   take it (unnest(?), anyarray's, anymultirange's and tsvector's: not unique). Not where a
   candidate pgmalli cannot judge may be the one, nor where none takes that many arguments."
  [kind ins i os]
  (let [ins (assoc ins i :unknown)]
    (boolean (when (and (seq os) (every? some? ins))
               (in-every-version
                os
                (fn [os]
                  (and (let [cs (candidates os (count ins))] (and (seq cs) (not (in-doubt? cs ins))))
                       (let [{:keys [decls] :as c} (chosen os ins (= :operators kind))]
                         (or (nil? c) (:ambiguous c)
                             (let [d (nth decls i)]
                               (or (= "\"any\"" d) (nil? (bound d (bind decls ins))))))))))))))

(defn takes-at?
  "Whether a candidate of a call with arguments of types ins among overloads os, in some
   version, takes a value of type t at position i."
  [ins i os t]
  (let [ins (assoc ins i t)]
    (boolean (some #(viable? % ins) (candidates os (count ins))))))

(defn set-returning?
  "Whether a function of overloads os may return a set: one of them does, or there is none."
  [os]
  (or (empty? os) (boolean (some :set os))))

(defn aggregate?
  "Whether every function of overloads os is an aggregate."
  [os]
  (boolean (and (seq os) (every? #(= :a (:kind %)) os))))
