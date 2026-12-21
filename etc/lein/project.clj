;; how does this work?
;; - run clj -M:dev/outdated
;; - this file gets updated
;; - copy aliases map into ./profiles.clj
(defproject foo "1.0.0"
  :aliases {:user {:dependencies [[org.clojars.lukaszkorecki/rumble "1.1.0.47"]]
                   :repl-options {:color false}
                   :aliases { ;; do not override `lein test`
                             "kaocha" ["run" "-m" "kaocha.runner"]

                             "outdated-check" ["with-profile" "+antq,-dev,-repl,-cloverage,-system,-base,-user"
                                               "run" "-m" "antq.core"]

                             "outdated" ["with-profile" "antq"
                                         "run" "-m" "antq.core" "--upgrade" "--force"]

                             "cloverage" ["with-profile" "+coverage"
                                          "cloverage"
                                          "-e" ".*dev.*"
                                          "-e" ".*repl.*"
                                          "-e" ".*benchmark.*"]

                             "cider-repl" ["with-profile" "+repl"
                                           "repl" ":headless"]}}

            :repl {:dependencies [[org.clojars.lukaszkorecki/rumble "1.1.0.47"]
                                  #_[nrepl/nrepl "1.8.0"]
                                  #_[cider/cider-nrepl "0.65.1"]]
                   :jvm-opts ^:replace ["-XX:-OmitStackTraceInFastThrow"
                                        "-Djdk.attach.allowAttachSelf"
                                        "-Dclojure.main.report=stderr"
                                        "-Djava.awt.headless=true"]
                   :repl-options {:color false}}

            :antq {:global-vars {*warn-on-reflection* false}
                   :jvm-opts ^replace ["-Dorg.slf4j.simpleLogger.defaultLogLevel=INFO"
                                       "-DLOG_LEVEL=INFO"
                                       "-XX:-OmitStackTraceInFastThrow"]
                   :dependencies [[com.github.liquidz/antq "RELEASE"]
                                  ;; silencelogs from antq
                                  ^:displace [org.slf4j/slf4j-api "RELEASE"]

                                  ;; these are needed when running checks
                                  ;; in repos with older dependencies
                                  [org.clojure/tools.reader "1.6.0"]
                                  [org.yaml/snakeyaml "2.7"]]}
            :coverage {:plugins [[lein-cloverage "1.2.4"]]}})
