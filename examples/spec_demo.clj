(ns spec-demo
  (:require [clojure.core.specs.alpha :as spec.defs]
            [clojure.spec.alpha :as s]
            [clojure.string :as str]))

;; Some Clojure Reader Syntax

;; 'foo => (quote foo)

;; '(x y z) => (quote (x y z))
;; '(x y z) => (list 'x 'y 'z)
;; '(x y z) is not (list x y z)
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;
;; basic validity checks
;;;;;;;;;;;;;;;;;;;;;;;;

(s/valid? string? "124")

(s/valid? string? 3)

(s/valid? string? nil)

(s/valid? list? '(1 2 3))

(s/valid? list? '(x y z))

(s/valid? (fn [x] (= 0 x)) 0)
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;; spec failure inspection

(s/explain string? "124")

(s/explain string? 3)

(s/explain-data string? 3)
(s/explain-str string? 3)
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;;;;;;;;;;;;;;;;;;;;
;; define own spec...
;;;;;;;;;;;;;;;;;;;;;

;; both
(s/def ::non-blank-string (s/and string?
                                 (complement str/blank?)))

(s/valid? ::non-blank-string "124")
(s/valid? ::non-blank-string "   23132  ")
(s/valid? ::non-blank-string "   ")
(s/valid? ::non-blank-string nil)
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;; one of

(s/def ::non-blank-string-or-number (s/or :non-blank-string ::non-blank-string
                                          :number number?))

(s/valid? ::non-blank-string-or-number 1)
(s/valid? ::non-blank-string-or-number "124")
(s/explain-data ::non-blank-string-or-number ["124"])

(s/def ::my-vector (s/cat :name string?
                          :number number?
                          :even-number (s/and number? even?)))

(s/def ::my-map (s/keys :req-un [::my-vector]))

(s/explain-data ::my-vector ["martin" 3 "bob"])
(s/explain-data ::my-vector ["martin" 3 42 "bob"])

(s/explain-data ::my-map {:my-vector ["martin" 3 42]
                          :junk-key "Spec doesn't know about this"})

(s/fdef quxx
  :args ::non-blank-string
  :ret any?)

;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Clojure's defn basic form
;; 
;; args to defn would then be '(foo [x] (+ x x))

(defn foo {} "docstring" "something else" [x] (+ x x))

(defn foo
  ([x] (+ x x))
  ([x y] (* x y)))

(foo 3)
(foo 3 7)

(s/valid? ::spec.defs/defn-args '(foo [x] (+ x x)))

(s/valid? ::spec.defs/defn-args '(foo {} "docstring" "something else" [x] (+ x x)))

(s/conform ::spec.defs/defn-args '(foo
                                   ([x] (+ x x))
                                   ([x y] (* x y))))

(s/conform ::spec.defs/defn-args '(foo "Docstring" [x] {} (+ x x)))

(s/unform ::spec.defs/defn-args
          (s/conform ::spec.defs/defn-args
                     '(foo [x] (+ x x))))
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;; defn-args fix from Yehonathan Sharvit in
;; https://blog.klipse.tech/clojure/2016/10/10/defn-args.html

;; defn, defn-, fn
(defn arg-list-unformer [a]
  (vec
   (if (and (coll? (last a)) (= '& (first (last a))))
     (concat (drop-last a) (last a))
     a)))

(s/def ::arg-list
  (s/and
   vector?
   (s/conformer identity arg-list-unformer)
   (s/cat :args (s/* ::spec.defs/binding-form)
          :varargs (s/? (s/cat :amp #{'&} :form ::spec.defs/binding-form)))))

(s/def ::args+body
  (s/cat :args ::arg-list
         :prepost (s/? map?)
         :body (s/* any?)))

(s/def ::defn-args
  (s/cat :name simple-symbol?
         :docstring (s/? string?)
         :meta (s/? map?)
         :bs (s/alt :arity-1 ::args+body
                    :arity-n (s/cat :bodies (s/+ (s/spec ::args+body))
                                    :attr (s/? map?)))))
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;; Parse some syntax
;; using clojure.spec's `conform` function...

(s/conform ::defn-args '(foo [x] (+ x x)))

(s/unform ::defn-args (s/conform ::defn-args '(foo [x] (+ x x))))

(s/conform ::defn-args '(foo ([x] (+ x x))
                             ([x y] (+ x y))))
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;; all `defn` are public to a namespace, but...
;;; What if I want to declare "extra public functions"

(defmacro defapi [& args]
  (let [conformed-args (s/conform ::defn-args args)
        updated-args (-> conformed-args
                         (update :meta (fn [meta] (assoc meta
                                                         :public-api
                                                         true))))
        unformed-args (s/unform ::defn-args updated-args)]
    (cons 'defn unformed-args)))

(s/conform ::defn-args '(defapi foo [x] (+ x x)))
(defn foo [x] (+ x x))
(meta #'foo)
(macroexpand-1 '(defapi foo [x] (+ x x)))
(defapi foo [x] (+ x x))

;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;; it is a public api, so we want to enforce docstrings

(s/def ::defapi-args
  (s/cat :name simple-symbol?
         :docstring ::non-blank-string
         :meta (s/? map?)
         :bs (s/alt :arity-1 ::args+body
                    :arity-n (s/cat :bodies (s/+ (s/spec ::args+body))
                                    :attr (s/? map?)))))

(s/fdef defapi-v2
  :args ::defapi-args
  :ret any?)

(defmacro defapi-v2 [& args]
  (let [conformed-args (s/conform ::defapi-args args)
        updated-args (-> conformed-args
                         (update :meta (fn [meta] (assoc meta
                                                         :public-api
                                                         true))))
        unformed-args (s/unform ::defn-args updated-args)]
    (cons 'defn unformed-args)))

(s/explain ::defapi-args '(foo
                           "here is my docstring, thank you very much..."
                           [x]
                           (+ x x)))

(macroexpand-1 '(defapi-v2 foo [x] (+ x x)))
(macroexpand-1 '(defapi-v2 foo
                  "I must have a docstring"
                  [x]
                  (+ x x)))

(meta #'foo)

;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;; Maybe we want some extra instrumentation around calls

;;; Lets see what the conformed args+body looks like...

(gensym "foo")

(->> '([x] (+ x x))
     (s/conform ::args+body))

;;; Lets just tackle adding instrumentation to the body (using println as example)

(defn wrap-enter-leave [name args+body]
  (let [conformed-arg-list (:args args+body)
        unformed-arg-list (s/unform ::arg-list conformed-arg-list)
        body (:body args+body)
        new-body [`(do
                     (println ~(str "entering function `" (str name)  " " (str unformed-arg-list) "`"))

                     (let [res# (do ~@body)]
                       (println ~(str "leaving function `" (str name)  " " (str unformed-arg-list) "`"))
                       res#))]]
    (assoc args+body :body new-body)))

;;; Lets see if we get the body right...

(wrap-enter-leave "some-fun" (->> '([x] (+ x x))
                                  (s/conform ::args+body)))

(wrap-enter-leave "some-fun" (->> '([x y]
                                    (let [z (* y y)]
                                      (* y x)))
                                  (s/conform ::args+body)))
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
;;
(s/fdef defapi-v3
  :args ::defapi-args
  :ret any?)

(defmacro defapi-v3 [& args]
  (let [conformed-args (s/conform ::defapi-args args)
        {:keys [name]} conformed-args
        updated-args (-> conformed-args
                         (update :meta (fn [meta] (assoc meta :public-api true)))
                         (update :bs (fn [bs]
                                       (case (first bs)
                                         :arity-1 [:arity-1 (wrap-enter-leave name (second bs))]
                                         :arity-n [:arity-n (->> (second bs)
                                                                 (map (partial wrap-enter-leave name))
                                                                 vec)]))))

        unformed-args (s/unform ::defn-args updated-args)]
    (cons 'defn unformed-args)))

(macroexpand-1 '(defapi-v3 foo
                  "I must have a docstring"
                  [x]
                  (+ x x)))

(defapi-v3 my-external-api-fn
  "I do a thing. This is an important docstring"
  [x y]
  (let [z (* y y)]
    (* x z)))

(meta #'my-external-api-fn)

(my-external-api-fn 1 2)

