# connect4

Connect4 in Clojure using minimax and alpha-beta pruning, playable in the terminal or in a graphical window

## Installation

git clone https://github.com/jonathanhuston/connect4.git

lein uberjar

or

docker pull jonathanhuston/connect4

## Usage

    $ java -jar connect4-0.1.0-SNAPSHOT-standalone.jar [- X O] [0 1 2 3 4 5 6 7 8 9] [-s]
    or
    $ docker run -i --rm jonathanhuston/connect4 [- X O] [0 1 2 3 4 5 6 7 8 9] [-s]

## GUI

    $ lein gui

Opens a window where you play red (X) against the computer playing cyan (O). You move first.

Click a column to drop a piece. When the game ends, click anywhere to play again.

The GUI always searches at depth 3 and takes no command line options.

Requires JDK 17 or newer and Leiningen. The GUI is not available in the Docker image.

### Standalone GUI jar

    $ lein with-profile gui uberjar

builds connect4-gui.jar somewhere under target/. Note that lein uberjar clears target/ first, so to have both jars, build the terminal jar before the GUI jar. To start the GUI from any directory, copy the jar and the launcher script into a directory on your PATH:

    $ cp "$(find target -name connect4-gui.jar)" bin/connect4-gui ~/bin/
    $ connect4-gui

The jar needs JDK 17 or newer, but not Leiningen. It can also be run directly with java -jar connect4-gui.jar.

## Options

The options below apply to the terminal version.

Player:  – (computer vs. computer), X (human first), O (computer first)

Depth:   0 to 9

Flag:    -s displays scores for all possible moves

Default: computer vs. computer at search depth 3, no score info
