;; opt-in via :npm-deps {:auto-install true}
(ns shadow.cljs.devtools.server.npm-deps-watch
  "service that re-runs the package manager install when package.json or a lock file
   changes while the server is running, then recompiles the running watches"
  (:require
    [clojure.java.io :as io]
    [shadow.jvm-log :as log]
    [shadow.cljs.npm-deps :as npm-deps]
    [shadow.cljs.devtools.server.supervisor :as super]
    [shadow.cljs.devtools.server.worker :as worker])
  (:import [java.util.concurrent Executors TimeUnit]))

(defn files-state [config]
  (let [install-dir (get-in config [:npm-deps :install-dir] ".")]
    (->> npm-deps/stamp-files
         (map #(io/file install-dir %))
         (mapv #(.lastModified %)))))

(defn check! [config supervisor state-ref]
  (let [{:keys [seen handled]} @state-ref
        now (files-state config)]
    (swap! state-ref assoc :seen now)
    ;; wait until the files stopped changing, something may still be writing them
    (when (and (= now seen) (not= now handled))
      (try
        (when (npm-deps/auto-install config)
          (doseq [build-id (super/active-builds supervisor)]
            (when-some [proc (super/get-worker supervisor build-id)]
              (worker/compile proc))))
        (catch Exception e
          (println (.getMessage e))))
      ;; taken after, the install may update the lock file
      (swap! state-ref assoc :handled (files-state config)))))

(defn start [config supervisor]
  (when (get-in config [:npm-deps :auto-install])
    (let [ex (Executors/newSingleThreadScheduledExecutor)
          ;; nothing handled yet, so the first check also covers servers not started via the CLI
          state-ref (atom {:seen nil :handled nil})

          check-fn
          (fn []
            (try
              (check! config supervisor state-ref)
              (catch Exception e
                (log/warn-ex e ::check-ex))))]

      {:ex ex
       :state-ref state-ref
       :fut (.scheduleWithFixedDelay ex check-fn 2 2 TimeUnit/SECONDS)})))

(defn stop [svc]
  (when svc
    (.shutdown (:ex svc))))
