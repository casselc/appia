;; ABOUTME: Generated routing checks against a small explicit strict-path oracle.
;; ABOUTME: Covers order independence, backtracking, raw captures, and rejected ambiguity.
(ns s-exp.appia-property-test
  (:require [clojure.string :as str]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [s-exp.appia :as appia])
  (:import (java.util LinkedHashMap)))

(set! *warn-on-reflection* true)

(defn- linked-routes
  "A route map whose seq order is exactly the given entries."
  [entries]
  (reduce (fn [^LinkedHashMap routes [route value]]
            (.put routes route value)
            routes)
          (LinkedHashMap.)
          entries))

(defn- materialize-match [matched]
  (when matched
    [(key matched) (into {} (val matched))]))

(defn- uri-segments [^String uri]
  (when (.startsWith uri "/")
    (if (= uri "/")
      []
      (str/split (subs uri 1) #"/" -1))))

(defn- route-segments [^String path]
  (if (= path "/")
    []
    (mapv (fn [segment]
            (cond
              (= segment "*") [:wildcard]
              (re-matches #"\{([^}]+)\}" segment)
              [:param (keyword (second (re-matches #"\{([^}]+)\}" segment)))]
              :else [:literal segment]))
          (str/split (subs path 1) #"/" -1))))

(defn- oracle-route-match
  "Matches the literal/whole-param/final-wildcard subset of Appia's grammar.
  The score implements literal > param > wildcard at each trie edge and an
  exact route end over an empty wildcard."
  [route uri-segs]
  (let [route-segs (route-segments (:path route))]
    (loop [route-index 0
           uri-index 0
           params {}
           score []]
      (if (= route-index (count route-segs))
        (when (= uri-index (count uri-segs))
          (assoc route :params params :score (conj score 4)))
        (let [[kind value] (nth route-segs route-index)]
          (case kind
            :wildcard
            (let [remaining (subvec (vec uri-segs) uri-index)
                  params (if (or (empty? remaining) (= [""] remaining))
                           params
                           (assoc params :* (str/join "/" remaining)))]
              (assoc route :params params :score (conj score 1)))

            :literal
            (when (and (< uri-index (count uri-segs))
                       (= value (nth uri-segs uri-index)))
              (recur (inc route-index) (inc uri-index) params (conj score 3)))

            :param
            (when (and (< uri-index (count uri-segs))
                       (not= "" (nth uri-segs uri-index)))
              (recur (inc route-index)
                     (inc uri-index)
                     (assoc params value (nth uri-segs uri-index))
                     (conj score 2)))))))))

(defn- oracle-match [routes method uri]
  (when-let [segments (uri-segments uri)]
    (let [candidates (keep (fn [route]
                             (when (= method (:method route))
                               (oracle-route-match route segments)))
                           routes)]
      (when-let [winner (last (sort-by :score candidates))]
        [(:value winner) (:params winner)]))))

(def ^:private simple-entries
  [[[:get "/"] :root]
   [[:get "/a"] :a]
   [[:post "/a"] :a-post]
   [[:get "/a/literal"] :literal]
   [[:get "/a/{id}"] :a-id]
   [[:get "/a/{id}/detail"] :detail]
   [[:get "/a/*"] :a-wild]
   [[:get "/b/{id}/x"] :b-x]
   [[:get "/b/{id}/y"] :b-y]
   [[:get "/c/"] :c-slash]
   [[:get "/*"] :root-wild]])

(def ^:private simple-oracle-routes
  (mapv (fn [[[method path] value]]
          {:method method :path path :value value})
        simple-entries))

(def ^:private gen-uri-segment
  (gen/elements ["" "a" "b" "c" "literal" "detail" "x" "y" "other"
                 "trace%20one" "trace%2Fchild" "%252F" "%zz" "+" "λ"]))

(def ^:private gen-simple-case
  (gen/tuple (gen/elements [:get :post :delete])
             (gen/vector gen-uri-segment 0 4)
             (gen/vector gen/nat (count simple-entries))))

(defn- ordered-by [entries order-keys]
  (->> entries
       (map-indexed vector)
       (sort-by (fn [[index _]] [(nth order-keys index) index]))
       (mapv second)))

(defspec simple-router-matches-explicit-oracle 300
  (prop/for-all [[method segments order-keys] gen-simple-case]
    (let [uri (if (empty? segments) "/" (str "/" (str/join "/" segments)))
          expected (oracle-match simple-oracle-routes method uri)
          generated-order (ordered-by simple-entries order-keys)
          forward (appia/router (linked-routes generated-order))
          reverse (appia/router (linked-routes (reverse generated-order)))]
      (= expected
         (materialize-match (appia/match forward {:request-method method :uri uri}))
         (materialize-match (appia/match reverse {:request-method method :uri uri}))))))

(def ^:private gen-token
  (gen/elements ["a" "b" "abc" "one2" "trace%20one" "λ"]))

(def ^:private pattern-entries
  [[[:get "/f/{left}-{right}/done"] :dash]
   [[:get "/f/{left}.{right}/done"] :dot]
   [[:get "/f/{id}"] :param]
   [[:get "/f/*"] :wildcard]])

(defspec equal-specificity-patterns-are-order-independent 200
  (prop/for-all [a gen-token
                 b gen-token
                 c gen-token
                 order-keys (gen/vector gen/nat (count pattern-entries))]
    (let [uri (str "/f/" a "-" b "." c "/done")
          entries (ordered-by pattern-entries order-keys)
          match-1 (materialize-match
                   (appia/match (appia/router (linked-routes entries))
                                {:request-method :get :uri uri}))
          match-2 (materialize-match
                   (appia/match (appia/router (linked-routes (reverse entries)))
                                {:request-method :get :uri uri}))]
      (= [:dash {:left a :right (str b "." c)}] match-1 match-2))))

(def ^:private backtracking-entries
  [[[:get "/files/{name}.json/deep"] :json-deep]
   [[:get "/files/{stem}.{ext}/meta"] :generic-meta]
   [[:get "/files/{id}/plain"] :plain]
   [[:get "/files/*"] :wildcard]])

(defspec captures-do-not-leak-while-backtracking 200
  (prop/for-all [stem gen-token
                 order-keys (gen/vector gen/nat (count backtracking-entries))]
    (let [entries (ordered-by backtracking-entries order-keys)
          matcher (appia/router (linked-routes entries))
          check (fn [uri]
                  (materialize-match
                   (appia/match matcher {:request-method :get :uri uri})))]
      (and (= [:generic-meta {:stem stem :ext "json"}]
              (check (str "/files/" stem ".json/meta")))
           (= [:plain {:id (str stem ".json")}]
              (check (str "/files/" stem ".json/plain")))
           (= [:wildcard {:* (str stem ".json/other")}]
              (check (str "/files/" stem ".json/other")))))))

(def ^:private gen-raw-segment
  (gen/elements ["plain" "trace%20one" "trace%2Fchild" "%252F" "%zz" "+"
                 "%00" "%E2%82%AC" "λ"]))

(defspec captures-remain-raw 200
  (prop/for-all [first gen-raw-segment
                 second gen-raw-segment]
    (let [matcher (appia/router {[:get "/v/{id}"] :param
                                 [:get "/w/*"] :wildcard})]
      (and (= [:param {:id first}]
              (materialize-match
               (appia/match matcher
                            {:request-method :get :uri (str "/v/" first)})))
           (= [:wildcard {:* (str first "/" second)}]
              (materialize-match
               (appia/match matcher
                            {:request-method :get
                             :uri (str "/w/" first "/" second)})))))))

(def ^:private gen-distinct-param-names
  (gen/bind (gen/elements ["id" "name" "slug" "value"])
            (fn [left]
              (gen/fmap (fn [right] [left right])
                        (gen/elements (remove #{left}
                                              ["id" "name" "slug" "value"]))))))

(defn- rejected? [entries]
  (try
    (appia/router (linked-routes entries))
    false
    (catch clojure.lang.ExceptionInfo _
      true)))

(defspec ambiguous-param-renames-are-rejected-in-every-order 200
  (prop/for-all [[left right] gen-distinct-param-names]
    (let [cases [[[:get (str "/u/{" left "}")] :left]
                 [[:get (str "/u/{" right "}")] :right]]
          shared [[[:get (str "/u/{" left "}/x")] :left]
                  [[:get (str "/u/{" right "}/y")] :right]]
          patterns [[[:get (str "/u/{" left "}.json/x")] :left]
                    [[:get (str "/u/{" right "}.json/y")] :right]]]
      (every? true?
              (for [entries [cases shared patterns]
                    ordered [entries (reverse entries)]]
                (rejected? ordered))))))
