(ns malli.test-schemas
  "Schemas and functions shared by several test namespaces. Requires only what they
  need, so that a test namespace can use them without loading malli.core-test."
  (:require [clojure.test.check.generators :as gen]
            [malli.core :as m]
            [malli.transform :as mt]))

(def generate-over6 (gen/large-integer* {:min 7}))

(def Over6
  (m/-simple-schema
   {:type :user/over6
    :pred #(and (int? %) (> % 6))
    :type-properties {:error/message "should be over 6"
                      :decode/string mt/-string->long
                      :json-schema/type "integer"
                      :json-schema/format "int64"
                      :json-schema/minimum 6
                      :gen/gen generate-over6}}))

(defn single-arity
  ([x] x)
  ([_ _] (m/-fail! ::arity-error)))
