(ns cljsh.resume
  "The Program Resume Protocol (OSC 7577) of the Rex terminal multiplexer: a
  cljsh in a Rex pane tells Rex to bring it back as cljsh, in its folder,
  after the Rex server or the machine restarts, when Rex's config trusts the
  command. Without OSC7577_TOKEN in the environment this does nothing. Like
  fish, cljsh keeps the token in its environment, so a program it runs (nvim) can
  report itself; cljsh reports again at the next prompt, after the program
  ends, so the pane comes back as cljsh."
  (:require [clojure.string :as str]
            [cljsh.state :as st])
  (:import [java.security MessageDigest]
           [java.util Base64]))

(defn token
  "The pane's token, or nil when it is missing or malformed."
  [env]
  (let [t (get env "OSC7577_TOKEN")]
    (when (and t (re-matches #"[A-Za-z0-9_-]{22,64}" t)) t)))

(defn- b64 [^String s] (.encodeToString (Base64/getEncoder) (.getBytes s "UTF-8")))

(defn- hex-sha256 [^String s]
  (let [d (.digest (MessageDigest/getInstance "SHA-256") (.getBytes s "UTF-8"))]
    (apply str (map #(format "%02x" (bit-and % 0xff)) d))))

(defn- reportable? [s] (and (string? s) (not (re-find #"[\x00-\x1f\x7f-\x9f]" s))))

(defn sequence-for
  "The OSC 7577 sequence that reports pid running argv in cwd at time
  (seconds), signed with token; nil when cwd cannot travel or it would pass
  the protocol's 2048 bytes."
  [{:keys [pid time argv cwd]} token]
  (when (and (every? reportable? argv) (reportable? cwd) (str/starts-with? cwd "/"))
    (let [body (str "pid=" pid ":time=" time ":argv=" (str/join "," (map b64 argv)) ":cwd=" (b64 cwd))
          s (str "\u001b]7577;" body ":mac=" (hex-sha256 (str body ":" token)) "\u001b\\")]
      (when (<= (count (.getBytes s "UTF-8")) 2048) s))))

(defonce ^:private last-report (atom nil))

(defn report
  "The sequence to write before this prompt, or nil: only in a Rex pane,
  and only when the folder changed or a line ran since the last report."
  [ran?]
  (when-let [t (token @st/env)]
    (let [cwd @st/cwd]
      (when (or ran? (not= cwd @last-report))
        (reset! last-report cwd)
        (sequence-for {:pid (.pid (java.lang.ProcessHandle/current))
                       :time (quot (System/currentTimeMillis) 1000)
                       :argv ["cljsh"] :cwd cwd}
                      t)))))
