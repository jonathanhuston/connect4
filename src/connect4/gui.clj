(ns connect4.gui
  (:require [quil.core :as q]
            [quil.middleware :as m]
            [connect4.game :as game]))

;; GUI constants
(def COLS 7)
(def ROWS 6)
(def CELL-SIZE 80)
(def PIECE-RADIUS 30)
(def BOARD-WIDTH (* COLS CELL-SIZE))
(def BOARD-HEIGHT (* ROWS CELL-SIZE))
(def STATUS-HEIGHT 60)
(def WINDOW-WIDTH BOARD-WIDTH)
(def WINDOW-HEIGHT (+ BOARD-HEIGHT STATUS-HEIGHT))

;; Colors
(def COLOR-BOARD [30 100 180])      ; Blue board
(def COLOR-EMPTY [240 240 255])     ; Light gray for empty slots
(def COLOR-X [220 50 50])           ; Red for X
(def COLOR-O [50 200 220])          ; Cyan for O
(def COLOR-BG [250 250 250])        ; White background
(def COLOR-TEXT [50 50 50])         ; Dark gray text
(def COLOR-HOVER [255 255 150 128]) ; Yellow hover highlight (with alpha)

;; Game state management
(defn initial-state []
  {:board game/init-board
   :current-player game/FIRST-PLAYER
   :game-over false
   :winner nil
   :human-player :x  ; Human plays as X
   :hover-col nil
   :ai-thinking false})

(defn column-from-x [x]
  "Convert x coordinate to column number (0-6)"
  (int (/ x CELL-SIZE)))

(defn valid-column? [col]
  (and (>= col 0) (< col COLS)))

(defn board-index [col row]
  "Convert column and row to board index"
  (+ col (* row COLS)))

(defn get-piece [board col row]
  "Get the piece at a specific column and row"
  (nth board (board-index col row) nil))

;; Drawing functions
(defn draw-piece [col row piece]
  "Draw a single piece (or empty slot) at the given position"
  (let [x (+ (* col CELL-SIZE) (/ CELL-SIZE 2))
        y (+ (* row CELL-SIZE) (/ CELL-SIZE 2))]
    (q/no-stroke)
    (case piece
      :x (apply q/fill COLOR-X)
      :o (apply q/fill COLOR-O)
      (apply q/fill COLOR-EMPTY))
    (q/ellipse x y (* 2 PIECE-RADIUS) (* 2 PIECE-RADIUS))))

(defn draw-board [board hover-col]
  "Draw the entire game board"
  ; Draw board background
  (apply q/fill COLOR-BOARD)
  (q/rect 0 0 BOARD-WIDTH BOARD-HEIGHT)

  ; Draw pieces
  (doseq [row (range ROWS)
          col (range COLS)]
    (draw-piece col row (get-piece board col row)))

  ; Draw hover highlight
  (when (and hover-col (valid-column? hover-col))
    (apply q/fill COLOR-HOVER)
    (q/rect (* hover-col CELL-SIZE) 0 CELL-SIZE BOARD-HEIGHT)))

(defn draw-status [state]
  "Draw the status bar at the bottom"
  (apply q/fill COLOR-BG)
  (q/rect 0 BOARD-HEIGHT WINDOW-WIDTH STATUS-HEIGHT)

  (apply q/fill COLOR-TEXT)
  (q/text-size 20)
  (q/text-align :center :center)

  (let [message (cond
                  (:ai-thinking state) "AI is thinking..."
                  (:game-over state) (case (:winner state)
                                       :x "Red (X) wins! Click to play again."
                                       :o "Cyan (O) wins! Click to play again."
                                       :tie "It's a tie! Click to play again.")
                  (= (:current-player state) (:human-player state)) "Your turn - click a column"
                  :else "AI's turn...")]
    (q/text message (/ WINDOW-WIDTH 2) (+ BOARD-HEIGHT (/ STATUS-HEIGHT 2)))))

;; Game logic integration
(defn make-move [state col]
  "Make a move in the given column, return updated state"
  (let [board (:board state)
        player (:current-player state)
        free-cols (set (game/free-columns board))]
    (if (and (valid-column? col) (contains? free-cols col))
      (let [new-board (game/drop-piece board col player)
            winner (game/game-over? new-board)]
        {:board new-board
         :current-player (game/next-player player)
         :game-over (boolean winner)
         :winner (when winner (if (= winner :tie) :tie winner))
         :human-player (:human-player state)
         :hover-col nil
         :ai-thinking false})
      state)))

(defn ai-move [state]
  "Have the AI make its move"
  (if (or (:game-over state)
          (= (:current-player state) (:human-player state)))
    state
    (let [col (game/best-move (:board state) (:current-player state))]
      (make-move state col))))

;; Quil sketch functions
(defn setup []
  "Setup function called once at start"
  (q/frame-rate 30)
  (q/smooth)
  (game/init-four-in-a-row!)
  (initial-state))

(defn update-state [state]
  "Update state each frame"
  ; If it's AI's turn and game is not over, make AI move
  (if (and (not (:game-over state))
           (not= (:current-player state) (:human-player state))
           (not (:ai-thinking state)))
    ; Set thinking flag, then do AI move on next frame
    (if (:ai-thinking state)
      (ai-move state)
      (assoc state :ai-thinking true))
    state))

(defn draw-state [state]
  "Draw the current state"
  (apply q/background COLOR-BG)
  (draw-board (:board state) (:hover-col state))
  (draw-status state))

(defn mouse-moved [state event]
  "Handle mouse movement for hover effect"
  (let [col (column-from-x (:x event))]
    (if (and (not (:game-over state))
             (= (:current-player state) (:human-player state))
             (valid-column? col)
             (< (:y event) BOARD-HEIGHT))
      (assoc state :hover-col col)
      (assoc state :hover-col nil))))

(defn mouse-clicked [state event]
  "Handle mouse clicks"
  (cond
    ; If game over, restart on any click
    (:game-over state)
    (do
      (game/reset-game!)
      (game/init-four-in-a-row!)
      (initial-state))

    ; If it's human's turn, try to make move
    (and (= (:current-player state) (:human-player state))
         (< (:y event) BOARD-HEIGHT))
    (make-move state (column-from-x (:x event)))

    ; Otherwise, no change
    :else state))

;; Main entry point
(defn -main [& args]
  (q/defsketch connect4-gui
    :title "Connect 4"
    :size [WINDOW-WIDTH WINDOW-HEIGHT]
    :setup setup
    :update update-state
    :draw draw-state
    :mouse-moved mouse-moved
    :mouse-clicked mouse-clicked
    :middleware [m/fun-mode]
    :features [:keep-on-top]))
