(ns fin-data.creds
  (:require [clojure.edn :as edn]
            [conceal.core :refer [reveal mk-opts key-from-env]]
            [clojure.tools.logging :as log])
  (:import [java.net.http
            HttpClient
            HttpRequest
            HttpResponse$BodyHandlers]
           [java.net URI]))

(defn decrypt-txt [txt]
  (-> txt
      (mk-opts (key-from-env))
      reveal))

(defn decrypt-creds [creds]
  (let [{:keys [user_id pass]} creds]
    (merge creds {:user (decrypt-txt user_id)
                  :pass (decrypt-txt pass)})))

(defn get-request [uri]
  (-> (HttpRequest/newBuilder)
      .GET
      (.uri (URI/create uri))
      (.setHeader "User-Agent" "Java 11+")
      .build))

(defn http-tx
  "Transmit an http request."
  [req]
  (-> (HttpClient/newHttpClient)
      (.send req (HttpResponse$BodyHandlers/ofString))))

(defn- fetch-account-record [uri]
  (-> uri
      get-request
      http-tx
      .body
      edn/read-string
      first))

(defn fetch-account [uri]
  (log/infof "fetch-account %s" uri)
  (try 
    (-> (fetch-account-record uri)
        decrypt-creds)
    (catch Exception e
      (log/error "fetch-account error" e)
      (throw (ex-info "Error fetching account creds"
                      {:uri uri}
                      e)))))

(defn fetch-account-user-id [uri]
  (log/infof "fetch-account-user-id %s" uri)
  (try
    (-> (fetch-account-record uri)
        :user_id
        decrypt-txt)
    (catch Exception e
      (log/error "fetch-account-user-id error" e)
      (throw (ex-info "Error fetching account user id"
                      {:uri uri}
                      e)))))

(comment

  (fetch-account
   "http://stout-pi4.local:8080/v1/config/account/gmail-tstout")

  ;;
  )