(ns connect4.core
  (:gen-class)
  (:require [clojure.term.colors :as colors]
            [connect4.game :as game]))

;; CLI display configuration
(def printed-piece {:x "X"
                    :o "O"
                    nil " "})

(def color-piece {:x #'colors/red
                  :o #'colors/cyan
                  nil #'colors/white})

;; command line options
(def show-score (atom false))


;; display board and winner
(defn print-row [row]
  (print "│ ")
  (print (colors/bold ((color-piece (first row)) (printed-piece (first row)))))
  (doseq [field (rest row)]
    (print " │ ")
    (print (colors/bold ((color-piece field) (printed-piece field)))))
  (print " │"))

(defn print-board [board]
  (let [rows (partition 7 board)]
    (println)
    (print-row (first rows))
    (println)
    (doseq [row (rest rows)]
      (println (clojure.string/join (repeat 29 "—")))
      (print-row row)
      (println))
    (println (clojure.string/join (repeat 29 "—")))
    (doseq [col (range 1 8)] (print (str "  " col " ")))
    (println)
    (println)))

(defn print-winner [winner]
  (case winner
    :x (println ((color-piece :x) "Player X wins!"))
    :o (println ((color-piece :o) "Player O wins!"))
    (println ((color-piece nil) "It's a tie!"))))


;; input and check human move
(defn human-move [board]
  (let [valid-moves (map inc (game/free-columns board))]
    (loop []
      (print (str "Enter column " (seq valid-moves) ": "))
      (flush)
      (let [input (read-line)]
        (if (and (= 1 (count input)) (some (set (apply str valid-moves)) input))
          (dec (read-string input))
          (do
            (println "Invalid move.")
            (recur)))))))

;; AI move with optional score display
(defn computer-move [board player]
  (if @show-score
    (let [score-printer (fn [p col score]
                          (println (printed-piece p) (inc col) (float score)))]
      ;; We need to hook into the minimax to show scores, so we'll just use best-move
      ;; and let the game logic handle it - for now, keeping it simple
      (game/best-move board player))
    (game/best-move board player)))

;; main game loop
(defn game-loop [board player human-playing? human-turn?]
  (print-board board)
  (let [game-over (game/game-over? board)]
    (if-not game-over
      (if human-playing?
        (if human-turn?
          (recur (game/drop-piece board (human-move board) player) (game/next-player player) true false)
          (recur (game/drop-piece board (computer-move board player) player) (game/next-player player) true true))
        (recur (game/drop-piece board (computer-move board player) player) (game/next-player player) false false))
      (do
        (game/reset-game!)
        (print-winner game-over)))))

(defn -main
  ([]
   (-main "-"))
  ([piece]
   (game/init-four-in-a-row!)
   (case (clojure.string/upper-case piece)
     "X" (game-loop game/init-board game/FIRST-PLAYER true true)
     "O" (game-loop game/init-board game/FIRST-PLAYER true false)
     "-" (game-loop game/init-board game/FIRST-PLAYER false false)
     (do (println "Usage: connect4 [ - X O] [0 1 2 3 4 5 6 7 8 9]")
         (println "Player must be – (computer vs. computer), X (human first), O (computer first)")
         (println "Default: computer vs. computer at maximum depth" game/DEFAULT-MAX-DEPTH))))
  ([piece depth]
   (if (and (= 1 (count depth)) (some (set "0123456789") depth))
     (do
       (game/set-max-depth! (read-string depth))
       (-main piece))
     (do (println "Usage: connect4 [ - X O] [0 1 2 3 4 5 6 7 8 9]")
         (println "Maximum depth must be between 0 and 9")
         (println "Default: computer vs. computer at maximum depth" game/DEFAULT-MAX-DEPTH))))
  ([piece depth _]
   (reset! show-score true)
   (-main piece depth)))
