;; org.httpkit.client as bb has it, over babashka.http-client: a request
;; runs when it is made, and its promise is delivered at once with
;; http-kit's response map (keyword headers, :opts), or {:opts :error} when
;; it failed. With a callback, the promise holds the callback's value.
(ns org.httpkit.client
  (:refer-clojure :exclude [get])
  (:require [babashka.http-client :as http]
            [clojure.string :as str]))

(def ^:private textual #"^(text/|application/(json|xml|javascript|x-www-form-urlencoded|edn)|.*\+(json|xml))")

(defn- body-as [as headers ^bytes bs]
  (case as
    :byte-array bs
    :stream (java.io.ByteArrayInputStream. bs)
    :text (String. bs "UTF-8")
    (if (re-find textual (str (clojure.core/get headers "content-type")))
      (String. bs "UTF-8")
      (java.io.ByteArrayInputStream. bs))))

(defn- respond [{:keys [method url headers query-params form-params body basic-auth as timeout follow-redirects]
                 :or {method :get follow-redirects true}
                 :as opts}]
  (let [opts (assoc opts :method method)]
    (try
      (let [r (binding [snabb.net/*allow-restricted* true]
                (http/request (cond-> {:method method :uri url :throw false :as :bytes
                                     :client (http/client (assoc http/default-client-opts
                                                                 :follow-redirects (if follow-redirects :normal :never)))}
                              headers (assoc :headers headers)
                              query-params (assoc :query-params query-params)
                              form-params (assoc :form-params form-params)
                              body (assoc :body body)
                              basic-auth (assoc :basic-auth basic-auth)
                              (and timeout (pos? timeout)) (assoc :timeout timeout))))
            hs (:headers r)]
        {:opts opts
         :status (:status r)
         :headers (into {} (map (fn [[k v]] [(keyword (str/lower-case k)) v])) hs)
         :body (body-as as hs (or (:body r) (byte-array 0)))})
      (catch Exception e {:opts opts :error e}))))

(defn request
  "Runs the request opts describes; a promise of its response, or of
  (callback response)."
  ([opts] (request opts nil))
  ([opts callback]
   (let [r (respond opts) p (promise)]
     (deliver p (if callback (callback r) r))
     p)))

(defmacro ^:private defreq [method]
  `(defn ~method
     ~(str "Issues an async HTTP " (str/upper-case (name method)) " request.")
     ([~'url] (~method ~'url nil nil))
     ([~'url ~'opts] (~method ~'url ~'opts nil))
     ([~'url ~'opts ~'callback] (request (assoc ~'opts :method ~(keyword (name method)) :url ~'url) ~'callback))))

(defreq get)
(defreq post)
(defreq put)
(defreq delete)
(defreq head)
(defreq patch)
(defreq options)
