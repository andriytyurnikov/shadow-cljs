(ns shadow.cljs.npm-deps
  "utility namespaces for installing npm deps found in deps.cljs files"
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.java.io :as io]
            [clojure.data.json :as json]
            [shadow.cljs.devtools.server.util :as util]
            [shadow.cljs.devtools.config :as config]
            [shadow.build.data :as data]
            [shadow.jvm-log :as log]))

(defn dep->str [dep-id]
  (cond
    (keyword? dep-id)
    ;; :some/foo? :react :@some/scoped?
    (subs (str dep-id) 1)

    (symbol? dep-id)
    (str dep-id)

    (string? dep-id)
    dep-id

    :else
    (throw (ex-info (format "invalid dependency id %s" dep-id) {}))))

(defn resolve-conflict
  [deps-to-install
   {a-version :version a-url :url :as a id :id}
   {b-version :version b-url :url :as b}]

  ;; FIXME: not actually resolving conflicts any longer because of semver.js removal
  ;; for now just ends up using the first declared version found on the classpath
  ;; should eventually do some kind of resolving but given how icky this whole thing
  ;; already is regardless I don't care for now.
  ;; should just remove the automatic install altogether and turn into standalone command
  ;; but that might break peoples project relying on automatic installs
  ;; this way they at least still get the proper dependency most of the time
  deps-to-install)

(defn resolve-conflicts [deps]
  (let [deps-to-install
        (reduce
          (fn [deps-to-install {:keys [id version] :as dep}]
            (if-let [conflict (get deps-to-install id)]
              (resolve-conflict deps-to-install conflict dep)
              (assoc deps-to-install id dep)))
          {}
          deps)]

    (vals deps-to-install)))

(defn guess-node-package-manager [config]
  (or (get-in config [:npm-deps :managed-by])
      (let [bun-lock (io/file "bun.lockb")]
        (when (.exists bun-lock)
          :bun))
      (let [pnpm-lock (io/file "pnpm-lock.yaml")]
        (when (.exists pnpm-lock)
          :pnpm))
      (let [yarn-lock (io/file "yarn.lock")]
        (when (.exists yarn-lock)
          :yarn))

      :npm))

(defn fill-packages-placeholder [install-cmd packages]
  (let [full-cmd
        (reduce
          (fn [x y]
            (if (= y :packages)
              (into x packages)
              (conj x y)))
          []
          install-cmd)]

    ;; if no :packages was replaced just append the packages
    (if (not= full-cmd install-cmd)
      full-cmd
      (into install-cmd packages))))

(defn run-cmd [config install-dir full-cmd]
  (let [full-cmd
        (if-not (:node-via-docker config)
          full-cmd
          (into ["docker" "run" "-i" "--rm" "-v" (str "\"" (.getAbsolutePath (io/file install-dir)) "\":/i") "-w" "/i" "node:18"] full-cmd))

        ;; FIXME: replace this on windows to properly locate npm/yarn binaries instead
        full-cmd
        (if (str/includes? (System/getProperty "os.name") "Windows")
          (into ["cmd" "/C"] full-cmd)
          full-cmd)

        _ (println (str "running: " (str/join " " full-cmd)))

        proc
        (-> (ProcessBuilder. (into-array full-cmd))
            (.directory (io/file install-dir))
            (.start))]

    (-> (.getOutputStream proc)
        (.close))

    (.start (Thread. (bound-fn [] (util/pipe proc (.getInputStream proc) *out*))))
    (.start (Thread. (bound-fn [] (util/pipe proc (.getErrorStream proc) *err*))))

    (.waitFor proc)))

(defn install-deps [config deps]
  (let [args
        (for [{:keys [id version]} deps]
          (str id "@" version))

        install-dir
        (get-in config [:npm-deps :install-dir] ".")

        install-package-json
        (io/file install-dir "package.json")

        install-cmd
        (or (get-in config [:npm-deps :install-cmd])
            (case (guess-node-package-manager config)
              :bun
              ["bun" "add" "--exact"]
              :pnpm
              ["pnpm" "add" "--save-exact"]
              :yarn
              ["yarn" "add" "--exact"]
              :npm
              ["npm" "install" "--save" "--save-exact"]))

        full-cmd
        (fill-packages-placeholder install-cmd args)]

    (when-not (.exists install-package-json)
      (io/make-parents install-package-json)
      (spit install-package-json "{}"))

    (run-cmd config install-dir full-cmd)))

(comment
  (install-deps
    {:npm-deps
     {:install-cmd ["hello" :packages "world"]}}
    [{:id "hello"
      :version "1.2.3"}]))

(defn get-deps-from-classpath []
  (let [deps
        (-> (Thread/currentThread)
            (.getContextClassLoader)
            (.getResources "deps.cljs")
            (enumeration-seq)
            (->> (map (fn [url]
                        (-> (slurp url)
                            (edn/read-string)
                            (select-keys [:npm-deps])
                            (assoc :url url))))
                 (into [])))]

    (vec (for [{:keys [url npm-deps]} deps
               [dep-id dep-version] npm-deps]
           {:id (dep->str dep-id)
            :version dep-version
            :url url}))
    ))

(defn read-package-json [install-dir]
  (let [package-json-file (io/file install-dir "package.json")]
    (if-not (.exists package-json-file)
      {}
      (-> (slurp package-json-file)
          (json/read-str)))))

(defn is-installed? [{:keys [id]} package-json]
  (or (get-in package-json ["dependencies" id])
      (get-in package-json ["devDependencies" id])
      (get-in package-json ["peerDependencies" id])))

(defn find-installed
  "node style lookup, with workspaces a package may be installed in a parent dir"
  [install-dir id]
  (loop [dir (.getAbsoluteFile (io/file install-dir))]
    (when dir
      (if (.exists (io/file dir "node_modules" id "package.json"))
        dir
        (recur (.getParentFile dir))))))

(defn missing-packages
  "ids declared in package.json that are not installed"
  [install-dir package-json]
  (->> (concat
         (keys (get package-json "dependencies"))
         ;; package managers skip these when NODE_ENV=production
         (when-not (= "production" (System/getenv "NODE_ENV"))
           (keys (get package-json "devDependencies"))))
       (remove #(find-installed install-dir %))
       (distinct)
       (sort)
       (vec)))

(def stamp-files
  ["package.json"
   "package-lock.json"
   "npm-shrinkwrap.json"
   "pnpm-lock.yaml"
   "yarn.lock"
   "bun.lock"
   "bun.lockb"])

(defn install-stamp
  "changes whenever package.json or a lock file does"
  [install-dir]
  (->> stamp-files
       (map #(io/file install-dir %))
       (filter #(.exists %))
       (map #(str (.getName %) " " (data/sha1-file %)))
       (str/join "\n")))

(defonce install-lock (Object.))

(defn auto-install
  "keeps node_modules in sync with package.json. runs the package manager install when
   declared packages are not installed, or when package.json or a lock file changed since
   the last install done here. opt-in via :npm-deps {:auto-install true}, never adds
   packages to package.json. returns true if it installed."
  [config]
  (locking install-lock
    (let [install-dir
          (get-in config [:npm-deps :install-dir] ".")

          stamp-file
          (io/file (:cache-root config ".shadow-cljs") "npm-install-stamp")

          last-stamp
          (when (.exists stamp-file)
            (slurp stamp-file))

          missing
          (missing-packages install-dir (read-package-json install-dir))

          write-stamp
          (fn []
            (io/make-parents stamp-file)
            (spit stamp-file (install-stamp install-dir)))]

      (cond
        (or (seq missing)
            (and last-stamp (not= last-stamp (install-stamp install-dir))))
        (let [install-cmd
              (case (guess-node-package-manager config)
                :bun ["bun" "install"]
                :pnpm ["pnpm" "install"]
                :yarn ["yarn" "install"]
                :npm ["npm" "install"])]

          (if (seq missing)
            (println (str "declared in package.json but not installed: " (str/join ", " missing)))
            (println "package.json or lock file changed since the last install"))

          (let [exit (run-cmd config install-dir install-cmd)]
            (when-not (zero? exit)
              (throw (ex-info (str (str/join " " install-cmd) " failed with exit code " exit) {:exit exit}))))

          ;; after, the install may update the lock file
          (write-stamp)
          true)

        ;; first run, nothing to compare to
        (not last-stamp)
        (do (write-stamp)
            false)

        :else
        false))))

(defn print-deps [all]
  (doseq [{:keys [id version url]} all]
    (prn [:npm-dep id version (str url)]))
  all)

(defn main
  ([]
   (main (config/load-cljs-edn!)))
  ([{:keys [npm-deps] :as config}]
   (let [{:keys [install-dir] :or {install-dir "."}}
         npm-deps

         package-json
         (read-package-json install-dir)

         deps
         (->> (get-deps-from-classpath)
              (sort-by :id)
              (print-deps)
              (resolve-conflicts)
              (remove #(is-installed? % package-json)))]

     (when (seq deps)
       (install-deps config deps)
       ))))

;; for clj -M / shadow-cljs run
(defn -main [& args]
  (main))

(comment
  (main {:node-via-docker true
         :npm-deps {:install-dir "tmp/npm-test"}} nil))