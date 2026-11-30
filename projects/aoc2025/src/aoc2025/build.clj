(ns aoc2025.build
  (:require
    [clojure.java.io :as io]
    [clojure.string :as str]))

(def target-path "_site/new/2025")

(defn notebook-paths []
  (->> (file-seq (io/file "projects/aoc2025/src/y2025"))
       (filter #(.isFile ^java.io.File %))
       (filter #(re-matches #"d\d{2}\.clj" (.getName ^java.io.File %)))
       (map str)
       sort
       vec))

(defn post-process [html]
  (-> (if-let [[_ title] (re-find #"<h1.*?>(.*?)</h1>" html)]
        (str/replace-first html #"<title>.*?</title>"
                           (java.util.regex.Matcher/quoteReplacement (str "<title>" title "</title>")))
        html)
      (str/replace-first #"<body[^>]*>"
                         "$0<nav aria-label=\"Navigasjon\"><a href=\"index.html\">2025</a></nav>")))

(defn index-html [paths]
  (str "<!doctype html><html lang=\"nb\"><head><meta charset=\"utf-8\">"
       "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">"
       "<title>Advent of Code 2025</title></head><body>"
       "<nav aria-label=\"Navigasjon\"><a href=\"../index.html\">Alle år</a></nav>"
       "<h1>Advent of Code 2025</h1><ul>"
       (str/join (for [path paths
                       :let [[_ day] (re-find #"/d(\d{2})\.clj$" path)]]
                   (str "<li><a href=\"y2025.d" day ".html\">Dag " day "</a></li>")))
       "</ul></body></html>"))

(defn build! [_]
  (let [paths (notebook-paths)]
    (when (empty? paths)
      (throw (ex-info "No 2025 notebooks found. Run the build from the workspace root." {})))
    (let [make! (requiring-resolve 'scicloj.clay.v2.api/make!)
          stop! (requiring-resolve 'portal.api/stop)]
      (try
        (let [result (make! {:source-path paths
                             :title "Advent of Code 2025"
                             :base-target-path target-path
                             :subdirs-to-sync []
                             :show false
                             :live-reload false
                             :post-process post-process})]
          (when (some nil? (:info result))
            (throw (ex-info "Clay failed to build a 2025 notebook." {})))
          (spit (io/file target-path "index.html") (index-html paths))
          {:target-path target-path :notebooks (count paths)})
        (finally (stop!))))))
