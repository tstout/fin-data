(ns fin-data.boa-parse
  (:require [clojure-mail.core :refer [search-inbox]]
            [clojure-mail.gmail :as gmail]
            [clojure.tools.logging :as log]
            [clojure-mail.message :as message]
            [fin-data.db-io :refer [insert-checking]]
            [clojure-mail.parser :refer [html->text]] 
            [clojure.string :as string :refer [includes? starts-with?]]
            [fin-data.creds :refer [fetch-account]]
            [fin-data.timers :refer [periodic-fn]])
  (:import [java.text SimpleDateFormat]
           [org.jsoup Jsoup]))

(defn legacy-date
  "Create a java.util.Date from the string of dd-MMM-yyyy. This is legacy
  in that it returns a java.util.Date (this what the clojure-mail lib requires)"
  [date-as-str]
  (-> (SimpleDateFormat. "dd-MMM-yyyy")
      (.parse date-as-str)))

(defn find-in-inbox
  "Basic convenience fn for searching an inbox. Note: this is an
   expensive operation on a large inbox."
  [search-term m]
  (let [{:keys [user pass]} m
        msgs (-> (gmail/store user pass)
                 (search-inbox search-term))]
    (doall
     (map message/read-message msgs))))

(defn recent-boa
  "Expensive operation, given the typical size of my inbox. Returns a 
   future so that interaction in a repl won't get blocked for a long 
   period of time. The default time frame is process emails from last 24 hours.
   Provide a second argument of a string representing the up-to date in the form
   dd-MM-YYY"
  ([m]
   (log/info "fetching emails beginning yesterday...")
   (recent-boa m :yesterday))
  ([m received-after-date]
   (let [after-date (if (keyword? received-after-date)
                      received-after-date
                      (legacy-date received-after-date))]
     (future
       (->> m
            (find-in-inbox [:received-after after-date])
            (filter #(let [addr (or (-> % :from first :address) "unknown")]
                       (includes? addr "bankofamerica"))))))))

(defn extract-body [msg]
  (let [{:keys [body]} msg]
    (condp #(starts-with? %2 %1) (or (:content-type body) "")
      "TEXT/HTML" (html->text (:body body))
      "TEXT/PLAIN" (:body body)
      "")))

(defn body-text [mail-msg]
  (-> mail-msg
      extract-body
      (.replaceAll "\\R" " ")
      #_(.replaceAll "\\$" "")
      (.replaceAll "\\$ " "")))

(defn find-amount
  "TODO - add docs here..."
  [words sign]
  (when-let [amt-index ((some-fn #(string/index-of % "Amount:")
                                 #(string/index-of % "Amount")) words)]
    (let [val-begin (string/index-of words \space amt-index)
          val-end    (string/index-of words \space (inc val-begin))
          actual-end (or val-end (.length words))]
      #_(tap> {:value-amt (subs words val-begin actual-end)})
      (-> (subs words val-begin actual-end)
          string/trim
          (string/replace #"\$" "")
          (string/replace #"," "")
          bigdec
          (* sign)))))

(def ^:private us-date-pattern
  (str "(?:(?:January|February|March|April|May|June|July|August|September|October|November|December"
       "|Jan|Feb|Mar|Apr|May|Jun|Jul|Aug|Sep|Sept|Oct|Nov|Dec)"
       "\\s+\\d{1,2},?\\s+\\d{4}|\\d{1,2}/\\d{1,2}/\\d{4})"))

(def ^:private us-date-regex
  (re-pattern (str "(?i)" us-date-pattern "\\b")))

(def ^:private labeled-us-date-regex
  (re-pattern
   (str "(?i)(?:\\b(?:purchase\\s+date|transaction\\s+date|date|when)\\s*:?"
        "\\s*(?:on\\s+)?|\\bon\\s*:\\s*)("
        us-date-pattern ")\\b")))

(defn- extract-us-date [text]
  (let [normalized (-> (or text "")
                       (string/replace "\u00a0" " ")
                       (string/replace #"\s+" " "))]
    (re-find us-date-regex normalized)))

(defn find-date
  "Extract a US-formatted date only when it follows a transaction date label."
  [words]
  (let [normalized (-> (or words "")
                       (string/replace "\u00a0" " ")
                       (string/replace #"\s+" " "))]
    (some-> (re-find labeled-us-date-regex normalized)
            second)))

(defn find-merchant
  "TODO - add docs here..."
  [words]
  (when-let [merch-index ((some-fn #(string/index-of % "made at")
                                   #(string/index-of % "Made at")
                                   #(string/index-of % "Where:")
                                   #(string/index-of % "From:")
                                   #(string/index-of % "From")
                                   #(string/index-of % "Type")
                                   #(string/index-of % "Merchant")) words)]
    (subs words
          (+ 4 merch-index)
          (min (+ 100 4 merch-index) (.length words)))))

(def ^:private merchant-labels
  ["made at" "where" "from" "merchant" "type"])

(def ^:private date-labels
  #{"purchase date" "transaction date" "date" "when" "on"})

(defn- html-cell-text [cell]
  (-> (.text cell)
      (string/replace #"\s+" " ")
      string/trim))

(defn- normalize-html-label [cell]
  (-> (html-cell-text cell)
      string/lower-case
      (string/replace #":$" "")))

(defn- canonical-merchant-label [label]
  (when label
    (cond
      (includes? label "made at") "made at"
      (contains? #{"where" "from" "merchant" "type"} label) label)))

(defn- date-label? [label]
  (contains? date-labels label))

(defn- find-html-merchant [html]
  (let [rows (mapv (fn [row]
                     (let [cells (->> (.children row)
                                      seq
                                      (filter #(= "td" (.tagName %)))
                                      vec)]
                       [(when (>= (count cells) 2)
                          (normalize-html-label (first cells)))
                        (when (>= (count cells) 2)
                          (html-cell-text (second cells)))]))
                   (.select (Jsoup/parse html) "tr"))]
    (some (fn [label]
            (some (fn [[row-label value]]
                    (when (and (= label (canonical-merchant-label row-label))
                               (not (string/blank? value)))
                      value))
                  rows))
          merchant-labels)))

(defn- html-transaction-rows [html]
  (map (fn [row]
         (let [cells (->> (.children row)
                          seq
                          (filter #(= "td" (.tagName %)))
                          vec)
               label-cell (first cells)]
           {:label (when label-cell
                     (normalize-html-label label-cell))
            :value (some-> (second cells) html-cell-text)
            :text (html-cell-text row)}))
       (.select (Jsoup/parse html) "tr")))

(defn- find-html-date [html]
  (some (fn [{:keys [label value]}]
          (when (date-label? label)
            (extract-us-date value)))
        (html-transaction-rows html)))

(defn- parse-html-amount [value sign]
  (when-let [amount (and value
                         (re-find #"[-+]?\s*\$?\s*[\d,]+(?:\.\d{1,2})?" value))]
    (-> amount
        (string/replace #"[,$\s]" "")
        bigdec
        (* sign))))

(defn- parse-multiple-html-transactions [mail-body]
  (let [html (get-in mail-body [:body :body])
        rows (html-transaction-rows html)
        amount-rows (filter #(= "amount" (:label %)) rows)
        sign (if (includes? (body-text mail-body) "credited") 1 -1)]
    (when (> (count amount-rows) 1)
      (->> rows
           (reduce (fn [txns {:keys [label value]}]
                     (if (= "amount" label)
                       (conj txns {:amt (parse-html-amount value sign)})
                       (if (seq txns)
                         (let [txns (if-let [merchant-label (canonical-merchant-label label)]
                                      (if (contains? (set merchant-labels) merchant-label)
                                        (update txns (dec (count txns)) assoc :merchant value)
                                        txns)
                                      txns)
                               date (when (date-label? label)
                                      (extract-us-date value))]
                           (if date
                             (update txns (dec (count txns)) assoc :on date)
                             txns))
                         txns)))
                   [])
           (filter #(some? (:amt %)))
           vec))))

(defn parse-body [mail-body]
  (let [words (body-text mail-body)
        html? (and (map? mail-body)
                   (starts-with? (string/upper-case
                                  (or (get-in mail-body [:body :content-type]) ""))
                                 "TEXT/HTML"))
        merchant (if html?
                   (find-html-merchant (get-in mail-body [:body :body]))
                   (find-merchant words))]
    {:on (if html?
           (or (find-html-date (get-in mail-body [:body :body]))
               (find-date words))
           (find-date words))
     :amt (find-amount words (if (includes? words "credited") 1 -1))
     :merchant merchant}))

(defn parse-transactions [mail-body]
  (or (when (and (map? mail-body)
                 (starts-with? (string/upper-case
                                (or (get-in mail-body [:body :content-type]) ""))
                               "TEXT/HTML"))
        (parse-multiple-html-transactions mail-body))
      [(parse-body mail-body)]))

(defn when-done
  "Invoke a fn when a future completes. Returns a future wrapping the result
   of the fn to call."
  [future-to-watch fn-to-call]
  (future (fn-to-call @future-to-watch)))

  ;;
  ;; If here from repl to reprocess previous dates due to whatever
  ;; failure reason, adjust the date on recent-boa (3rd arg) call as desired.
  ;;
(defn extract-values-from-txns []
  (when-done
   (recent-boa (fetch-account
                "http://localhost:8080/v1/config/account/gmail-tstout")
               #_"10-Aug-2026")
   (fn [fut-result] (mapcat parse-transactions fut-result))))

(defn pull-txns []
  (try
    (log/info "Excecuting email poll2...")
    (let [parsings @(extract-values-from-txns)]
      (log/infof "Found %d transactions...inserting" (count parsings))
      (doseq [txn (filter map? parsings)]
        (if (every? nil? (vals txn))
          (log/info "Email encountered without any amount...expected")
          (insert-checking txn))))
    (catch Exception exception
      (log/error exception "Exception while pulling transactions"))))

(defn poller [minutes]
  (periodic-fn (* 1000 60 minutes)
               pull-txns))

;; (def email-poller
;;   (delay (poller 5)
;;          (log/info "Email poller started - 5 minute interval")))

(comment
  *e
  (add-tap println)
  (remove-tap println)
  
  (def recent (recent-boa (fetch-account
                           "http://stout-pi4:8080/v1/config/account/gmail-tstout")
                          "18-Nov-2026"))
  
  (realized? recent)

  @recent

  (def example-1 (nth (vec @recent) 0))
  (def example-2 (nth (vec @recent) 1))
  (def example-3 (nth (vec @recent) 2))
  (def example-4 (nth (vec @recent) 3))
  (def example-5 (nth (vec @recent) 4))

  (-> example-1 :body)

  (parse-body example-1) 
  (parse-body example-2) 
  (parse-body example-3)
  (parse-body example-4)
  (parse-body example-5)

  (spit 
   "test/resources/multi-txn.edn" 
   (with-out-str (clojure.pprint/pprint example-1)))



  (type @recent)

  (count (vec @recent))

  (realized? recent)

  (def email (-> "/Users/tstout/src/fin-data/email.edn"
                 slurp
                 clojure.edn/read-string))
  email

  (parse-body email)

  (nth @recent 2)
  (count @recent)

  (first @recent)

  (count @recent)

  (def parsings (extract-values-from-txns))
  (nth @parsings 1)

  (realized? parsings)
  (count @parsings)
  parsings

  (first @parsings)

  (legacy-date "02-Jul-2024")

  (pull-txns)

    ;;
  )
