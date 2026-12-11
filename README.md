# Blinq in Prolog

A terminal version of the abstract board game **Blinq**, written in Prolog. You can play against a friend or against an AI, and a live evaluation bar shows who is winning.

<p align="center">
  <img src="docs/media/hero.gif" alt="Two level-2 AIs playing a full game of Blinq, with the evaluation bar filling up as red takes over" width="800">
</p>

## About

[Blinq](https://boardgamegeek.com/boardgame/271266/blinq) is a two-player connection game by nestorgames. Every piece is a 2×2 square with one half in each player's colour. Players take turns placing pieces on the board or stacking them on top of each other. Each player tries to build an unbroken path of their own colour across the board.

We built it for the **Functional and Logic Programming (PFL)** course at **FEUP** (Faculty of Engineering, University of Porto) in the 3rd year of the L.EIC degree, 2024/25. It was a two-person team project (group `T02_Blinq_04`), developed from December 2024 to January 2025. All of it is pure Prolog. The interface is drawn in the terminal with Unicode block characters and ANSI colours.

## Features

- **Three game modes:** Human vs Human, Human vs AI (you pick who starts) and AI vs AI.
- **Two AI levels:**
  - Level 1 plays a random valid move.
  - Level 2 is greedy. It always takes a winning move if one exists. Otherwise it picks the move with the best evaluation.
- **Live evaluation bar.** The column between the two boards fills with each player's colour according to how good the position is for them. It updates after every move, for human and AI players alike.
- **Two views of the board:** the left board shows the colours, and the right board shows the stack height of every cell.
- **Configurable games:**
  - board size of 5×5 or 4×4 pieces
  - 3 starting layouts: traditional, full first level, and a partly filled board
  - 7 colours to choose from for each player
- **Input validation everywhere.** An invalid option, piece or coordinate asks again instead of crashing. Typing `exit.` during your turn gives up the game.

### How to play

| | Player 1 | Player 2 |
|---|---|---|
| Colour | Colour 1 (red in the GIF) | Colour 2 (blue in the GIF) |
| Goal | Connect **top ↔ bottom** | Connect **left ↔ right** |

On your turn you place one 2×2 piece. You enter three things, each as a Prolog term ending with a period:

1. **Piece type** (`1.` to `4.`): one of the four rotations of the two-colour block. The panel under the board shows all four in the current colours. Piece 1 has player 1's colour on top, piece 2 has it on the left, piece 3 on the bottom and piece 4 on the right.
2. **X coordinate**, from `1.` to `9.` (or `7.` on the 4×4 board).
3. **Y coordinate**, from `1.` to `9.` (or `7.` on the 4×4 board).

The `(X, Y)` coordinate is the bottom-left cell of the piece. Pieces can go in two places:

- **On the ground:** on four empty cells at odd coordinates.
- **On top of other pieces:** on four cells at the same height. The new piece must be offset by one cell from the level below, so it straddles the pieces underneath. That is how paths cross each other.

The first player to connect their two sides wins. The game is a draw if both players connect at the same moment, or if the pieces run out.

## Gallery

<table>
  <tr>
    <td><img src="docs/media/screenshots/01-main-menu.png" alt="Main menu" width="400"></td>
    <td><img src="docs/media/screenshots/02-color-config.png" alt="Colour configuration" width="400"></td>
  </tr>
  <tr>
    <td align="center">Main menu</td>
    <td align="center">Choosing player colours</td>
  </tr>
  <tr>
    <td><img src="docs/media/screenshots/03-human-vs-ai.png" alt="Human vs AI game, entering a move" width="400"></td>
    <td><img src="docs/media/screenshots/04-ai-vs-ai-4x4.png" alt="AI vs AI on the 4x4 board" width="400"></td>
  </tr>
  <tr>
    <td align="center">Human vs AI: entering a move</td>
    <td align="center">AI vs AI on the 4×4 board</td>
  </tr>
  <tr>
    <td><img src="docs/media/screenshots/05-winner.png" alt="Winner banner" width="400"></td>
    <td><img src="docs/media/screenshots/06-late-game.png" alt="Late game with pieces stacked three levels high" width="400"></td>
  </tr>
  <tr>
    <td align="center">Player 1 wins</td>
    <td align="center">Late game: stacks three levels high (right board)</td>
  </tr>
</table>

A full AI-vs-AI game is also available as a short clip: [`docs/media/clips/ai-vs-ai-game.mp4`](docs/media/clips/ai-vs-ai-game.mp4).

## Tech stack and technical highlights

**Language:** Prolog (written for SICStus Prolog 4.9; also runs on SWI-Prolog). It uses only `library(lists)` and `library(random)`. There are no external dependencies.

- **Win detection with depth-first search** (`gameOver.pl`).
  - For player 1, every cell of their colour in the top row is used as a seed. The search then runs a DFS over neighbouring cells of the same colour. Player 1 wins if the search reaches the bottom row. Player 2 is checked the same way, from the left column to the right column.
  - When both players connect at once, the game is a tie.
- **Position evaluation and the evaluation bar** (`game.pl`, `value/3` and `ratio_value/2`). Every position gets a score between 0 and 1:
  - If the player to move has a winning move, the score is 1 or 0. The program finds winning moves by trying every legal move and running the win check on each result.
  - Otherwise, a heuristic compares the most-filled column and row of the two colours.
  - If the opponent has a winning move available, the score shifts by ±0.15.

  The same score is drawn as the bar between the boards and is used by the level-2 AI to pick its move. The bar therefore shows what the AI "sees".
- **Greedy AI** (`choose_move/3`). It generates all legal moves with `setof/3` and takes an immediate win if there is one. Otherwise it keeps the move that pushes the evaluation furthest in its own favour.
- **Stacking rules as data.** The board is a pair of 2D lists, one for colours and one for heights. Two clauses of `validate_coordinates/5` cover both rules: ground placement on the odd grid, and offset stacking on equal-height cells. Level parity decides which grid applies.
- **Menu as a state machine** (`menu.pl`). The flow from menu to config to mode to level to game is a set of `state/5` clauses linked by `transition/3` facts.
- **Terminal rendering** (`display.pl`, `colors.pl`). Everything is drawn with box-drawing and shading characters (`█ ▓ ▒`) and ANSI escape codes:
  - the board border shows each player's goal sides in their colour
  - the turn panel previews all four pieces in the current colours

## Project structure

```
.
├── game.pl       # entry point (play/0): game loop, input, move/3, valid_moves/2, evaluation, AI
├── gameOver.pl   # win/tie detection (DFS connectivity check)
├── board.pl      # initial boards and height maps for every size/style, piece definitions
├── menu.pl       # menu state machine (state/5 + transition/3)
├── display.pl    # board, evaluation bar, banners and menus
├── colors.pl     # ANSI colour codes and colour selection
├── test.pl       # hand-built game states used to test the win detection
└── docs/         # media and portfolio metadata
```

Each turn runs through this loop:

```mermaid
flowchart LR
    A[play_turn] --> B{game_over?}
    B -- winner / tie --> C[banner + menu]
    B -- no --> D[display_game<br/>boards + eval bar]
    D --> E[what_move<br/>human input or AI]
    E --> F[move/3<br/>new state]
    F --> A
```

## Build and run

There is nothing to build. You only need a Prolog interpreter. Run these commands from the repository root, because `game.pl` loads the other files by relative path.

**SICStus Prolog 4.9** (the version the project was written for):

```prolog
$ sicstus
| ?- [game].
| ?- play.
```

**SWI-Prolog** (free; tested on macOS with SWI-Prolog 11, installed with `brew install swi-prolog`):

```sh
swipl -g "use_module(library(clpfd), [transpose/2]), consult(game), play" -t halt
```

SICStus's `library(lists)` includes `transpose/2`, but SWI-Prolog's doesn't. The `use_module` part of the command imports it from `clpfd`. Apart from that, the code runs unchanged.

Every input is a Prolog term, so end each one with a period: `1.`, `exit.`, and so on. Use a terminal with ANSI colour and Unicode support. The game needs about 80 columns.

## Credits

| | Role |
|---|---|
| **Alexandre Torres Costa** | Win detection (DFS), move validation, colour system, AI, menus and board configurations |
| **Sofia Afonso Gonçalves** | UI design and board rendering, input validation, evaluation (value) mechanics |

The work was split about 50/50. Blinq is published by [nestorgames](https://nestorgames.com/). This repository is a student implementation of its rules.

## Links

- Official rules: [Blinq rulebook (PDF)](https://nestorgames.com/rulebooks/BLINQ_A5_EN.pdf) · [BoardGameGeek](https://boardgamegeek.com/boardgame/271266/blinq)
- [SICStus Prolog documentation](https://sicstus.sics.se/sicstus/docs/latest4/html/sicstus.html)
