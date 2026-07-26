# Maze Generator

A maze generator implemented in Haskell using **random DFS** and a simple **randomized growth algorithm**.

## Features

- Generate mazes of arbitrary size (`width x height`)
- Configurable start and end positions
- Acyclic structure with exactly one correct path
- Growth factor parameter to control average decoy path length (somewhat changes difficulty)
- ASCII rendering for console output

## Installation

This project uses **Stack**.

- navigate to the root directory
- build the executable with `stack build`
- run it with `stack exec MazeGenerator ...`

## Usage

The executable accepts the following command line arguments

```bash
MazeGenerator <width> <height> <startX> <startY> <endX> <endY> <growthFactor>
```

The maze dimensions mean the number of intersection blocks, not the number of characters, the actual character dimensions of the resulting ASCII are `2(2n + 1)` horizontally and `2n + 1` vertically.

The growth factor is a float value in range of `[1, +inf)` where value of `1.0` means no leaf bis when building the maze tree (results in a lot of short decoy paths) and values close to infinity result in very small number of long decoy paths. You can think of it as a parameter that is directly related to the relative average decoy path length.

The result is an ASCII art of a maze similar to

```
[][][][][][][][][]  
[]><[]          []  
[]  []  [][][]  []  
[]      []      []  
[]  [][][]  []  []  
[]  []  []  []  []  
[][][]  []  [][][]  
[]            <>[]  
[][][][][][][][][]  
```

Where the start position is marked with `><` and the finish with `<>`.

## Developer guide

The project is just two small modules for simplicity
- `Main.hs` - executable entry point
- `MazeGenerator.hs` - contains all type definitions and functions
  Exposes:
	- `data WallDirection deriving (Show, Eq, Enum, Bounded)` - enum with the directions of possible walls in an intersection
	- `data Tile` - record with necessary info for each intersection
	- `data Maze` - record containing all maze data, building state
	- `generateMaze :: MonadRandom m => Int -> Int -> (Int, Int) -> (Int, Int) -> Float -> m Maze` - build a maze with given parameters (same order as executable parameters) in a monadic context of the `MonadRandom` monad
	- `printMaze :: Maze -> String` - converts the maze to a simple ASCII art

### Requirements

- GHC
- Stack and Cabal
- Dependencies:
    - `MonadRandom`
    - `mtl`