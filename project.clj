(defproject connect4 "0.1.0-SNAPSHOT"
  :description "FIXME: write description"
  :url "http://example.com/FIXME"
  :license {:name "EPL-2.0 OR GPL-2.0-or-later WITH Classpath-exception-2.0"
            :url "https://www.eclipse.org/legal/epl-2.0/"}
  :dependencies [[org.clojure/clojure "1.11.1"]
                 [clojure-term-colors "0.1.0"]
                 [quil "4.3.1563"]]
  :main ^:skip-aot connect4.core
  :aliases {"gui" ["run" "-m" "connect4.gui"]}
  ; dark macOS title bar for the GUI window; ignored on other platforms
  :jvm-opts ["-Dapple.awt.application.appearance=NSAppearanceNameDarkAqua"]
  :target-path "target/%s"
  :profiles {:uberjar {:aot :all}
             ; no auto-clean, so building the GUI jar keeps the CLI jar in target/
             :gui {:main connect4.gui
                   :uberjar-name "connect4-gui.jar"
                   :auto-clean false}})
