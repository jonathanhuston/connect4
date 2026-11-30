(ns connect4.game)

;; Board and player definitions
(def init-board (vec (repeat 42 nil)))

(def four-in-a-row (atom []))

(def next-player {:x :o
                  :o :x})

;; Game constants
(def FIRST-PLAYER :x)

(def X-WINS 1000)
(def O-WINS -1000)
(def TIE 0)

(def DEFAULT-MAX-DEPTH 3)
(def INF 1000000)
(def NINF -1000000)

;; Configuration
(def max-depth (atom DEFAULT-MAX-DEPTH))

;; Board operations
(defn drop-piece [board column player]
  (let [square (last (keep-indexed #(when (and (nil? %2) (= column (mod %1 7))) %1) board))]
    (assoc board square player)))

(defn free-columns
  "which columns aren't full?"
  [board]
  (let [top-row (first (partition 7 board))]
    (keep-indexed #(when (nil? %2) %1) top-row)))

(defn squares-with-piece [board player]
  (set (keep-indexed #(when (= player %2) %1) board)))

(defn four-in-a-row? [board player]
  (let [set-of-squares (squares-with-piece board player)]
    (some #(every? set-of-squares %) @four-in-a-row)))

(defn game-over? [board]
  (cond
    (four-in-a-row? board :x) :x
    (four-in-a-row? board :o) :o
    (not-any? nil? board) :tie
    :else false))

;; Minimax with alpha-beta pruning
(declare -best-move)

(defn evaluate-position [board player]
  (let [full-board (squares-with-piece (replace {nil player} board) player)
        all-fours (filter #(every? full-board %) @four-in-a-row)
        player-score (apply + (map #(inc (quot (first %) 7)) all-fours))]
    player-score))

(defn positional-score [board]
    (- (evaluate-position board :x) (evaluate-position board :o)))

(defn score
  ([board column player depth alpha beta]
   (score board column player depth alpha beta nil))
  ([board column player depth alpha beta score-callback]
   (let [new-board (drop-piece board column player)
         this-score (case (game-over? new-board)
                      :x X-WINS
                      :o O-WINS
                      :tie TIE
                      (if (= depth @max-depth)
                        (positional-score new-board)
                        (score new-board
                               (-best-move new-board (next-player player) (inc depth) alpha beta)
                               (next-player player)
                               (inc depth)
                               alpha
                               beta)))]
     (when (and score-callback (= depth 0))
       (score-callback player column this-score))
     this-score)))

(defn minimax [board valid-moves player depth alpha beta scores score-callback]
  (if (seq valid-moves)
    (let [move (first valid-moves)
          s (score board move player depth alpha beta score-callback)
          new-alpha (if (= player :x) (max s alpha) alpha)
          new-beta (if (= player :o) (min s beta) beta)
          remaining-moves (if (> new-alpha new-beta) nil (rest valid-moves))]
      (recur board remaining-moves player depth new-alpha new-beta (conj scores [move s]) score-callback))
    scores))

(defn -best-move
  ([board player depth alpha beta]
   (-best-move board player depth alpha beta nil))
  ([board player depth alpha beta score-callback]
   (let [valid-moves (free-columns board)
         scores (minimax board valid-moves player depth alpha beta [] score-callback)
         sorted-scores (sort-by #(second %) (if (= player :x) > <) (shuffle scores))]
     (first (first sorted-scores)))))

(defn best-move
  ([board player]
   (best-move board player nil))
  ([board player score-callback]
   (-best-move board player 0 NINF INF score-callback)))

;; Initialization
(defn init-four-in-a-row!
  "initialize all four-in-a-row combinations
  top-left: 0, top-right: 6, bottom-left: 35, bottom-right: 41"
  []
  (let [horizontal (partition 4 (for [y (range 6) x (range 4) d (range 4)] (+ (* y 7) x d)))
        vertical (partition 4 (for [d (range 3) x (range 7) y (range 4)] (+ x (* y 7) (* d 7))))
        diagonal-pos (partition 4 (for [d (range 3) x (range 4) y (range 4)] (+ x (* y 8) (* d 7))))
        diagonal-neg (partition 4 (for [d (range 3) x (range 3 7) y (range 4)] (+ x (* y 6) (* d 7))))]
    (swap! four-in-a-row into (concat horizontal vertical diagonal-pos diagonal-neg))))

(defn reset-game! []
  (reset! four-in-a-row [])
  (reset! max-depth DEFAULT-MAX-DEPTH))

(defn set-max-depth! [depth]
  (reset! max-depth depth))
