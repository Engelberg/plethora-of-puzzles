(defproject plethora-of-puzzles "0.1.0-SNAPSHOT"
  :description "A gallery of logic puzzles and classic CP/OR benchmarks modeled with rolling-stones"
  :url "https://github.com/Engelberg/plethora-of-puzzles"
  :license {:name "Eclipse Public License"
            :url "http://www.eclipse.org/legal/epl-v10.html"}
  :dependencies [[org.clojure/clojure "1.12.8"]
                 [rolling-stones "2.0.1"]
                 [better-cond "2.1.0"]
                 [org.ow2.sat4j/org.ow2.sat4j.core "2.3.6"]
                 [org.ow2.sat4j/org.ow2.sat4j.pb "2.3.6"]]
  :jvm-opts ["-Djava.io.tmpdir=target/tmp"])
