module MazeGenerator (generateMaze, printMaze, Maze, Tile, WallDirection) where 
import Control.Monad.Random
import Control.Monad.State
import Control.Monad.Except

--- enum for storing wall directions in a tile / intersection ---
data WallDirection = WallUp | WallDown | WallLeft | WallRight deriving (Show, Eq, Enum, Bounded)

--- record holding all data for a given tile / maze intersection ---
data Tile = Tile  
  { position   :: (Int, Int)
  , walls      :: [(WallDirection, Bool)]
  , visited    :: Bool
  } deriving (Show)

data Maze = Maze
  { grid        :: [[Tile]]         -- current state of all intersections
  , discovered  :: [(Tile, Float)]  -- used for randomised growth - holds all growable tiles with corresponding weights
  , width       :: Int              
  , height      :: Int
  , start       :: (Int, Int)
  , end         :: (Int, Int)
  } deriving (Show)

data MazeError = StopRecursion | OtherError String  -- error type used inside the nested monad
    deriving (Show, Eq)

type MazeM m = ExceptT MazeError (StateT Maze m)  -- nested monad used to define the maze algorithms

--- main maze generation function ---
generateMaze :: MonadRandom m => Int -> Int -> (Int, Int) -> (Int, Int) -> Float -> m Maze
generateMaze n m from to growthFactor = do
    let initialMaze = Maze  -- initialize the tiles
            [ [ Tile (x, y) [(WallUp, True), (WallDown, True), (WallLeft, True), (WallRight, True)] False | x <- [0..n-1] ] | y <- [0..m-1] ]
            [] n m from to
    pathMaze <- buildInitialPath initialMaze  -- initial path
    growToFill growthFactor pathMaze  -- fill the rest with decoy paths

--- encapsulates the initial path building in monadic context ---
buildInitialPath :: MonadRandom m => Maze -> m Maze
buildInitialPath mz0 = execStateT (runExceptT (dfs (start mz0))) mz0
  where
    -- monadic function containing the random dfs algorithm
    dfs :: MonadRandom m => (Int,Int) -> MazeM m ()
    dfs pos = do
        markVisited pos                                                      -- mark tile as visited inside the grid
        addDiscovered pos 1                                                  -- copy to the discovered tiles with a default weight
        final <- gets (\mz -> end mz)                                    
        if final == pos                                                      -- check if we are on the finishing tile
            then throwError StopRecursion                                    -- break out of recursion while preserving state value
            else do                                                          -- go on with recursion
                dirs <- possibleDirections pos                               -- find possible directions
                order <- lift (shuffle dirs)                                 -- shuffle them
                forM_ order $ \dir -> do                                     -- do recursion on all of them
                    let pos' = move pos dir
                    seen <- gets (\mz -> visited (tileAt mz pos'))
                    unless seen $ do                                         -- only proceed if tile wasnt visited yet
                        carveWall pos dir                                    -- update walls
                        dfs pos'                                             -- recursive call

--- encapsulates the random tree growth for decoy path generation ---
growToFill :: MonadRandom m => Float -> Maze -> m Maze
growToFill growthFactor maze = execStateT (runExceptT (growthLoop growthFactor)) maze
  where
    -- monadic function containing the main loop
    growthLoop :: MonadRandom m => Float -> MazeM m ()
    growthLoop gf = do
        res <- chooseGrowthStep                -- chooses the tile and direction to grow
        case res of
          Nothing -> throwError StopRecursion  -- if no tile found, break
          Just (pos, dir) -> do                -- else proceed
            carveWall pos dir                  -- update walls
            let pos' = move pos dir            -- get new tile coordinates
            markVisited pos'                   -- mark tile as visited inside the grid
            addDiscovered pos 1.0              -- copy tiles to the list
            addDiscovered pos' gf              -- -
            growthLoop gf                      -- recursive call
      where
        -- repeatedly chooses weighted random tiles from the list until finding one with a free side
        chooseGrowthStep :: MonadRandom m => MazeM m (Maybe ((Int, Int), WallDirection))
        chooseGrowthStep = do
            res <- weightedTileChoice                                        -- get the random tile
            case res of
              Nothing -> return Nothing                                      -- return nothing if no tiles to choose from
              Just (tile, _) -> do
                let pos = position tile
                dirs <- possibleDirections pos                               -- get possible directions
                if null dirs                                                 -- see if there are any
                    then chooseGrowthStep                                    -- recursive call if none
                    else do                                                  -- else choose random one and return
                        dir <- lift (randomChoice dirs)
                        return $ Just (pos, dir)

--- copies a tile at given coordinates from the grid to the list of discovered tiles with a given weight value ---
addDiscovered :: Monad m => (Int, Int) -> Float -> MazeM m ()
addDiscovered pos weight = do
    mz <- get
    tile <- tileAtM pos
    put mz { discovered = [(tile, weight)] ++ (discovered mz) }

--- returns a weighted choice from the discovered tiles and removes it from the list ---
weightedTileChoice :: MonadRandom m => MazeM m (Maybe (Tile, Float))
weightedTileChoice = do
    mz <- get
    let dis = discovered mz                  -- get the list of discovered
    case dis of
      [] -> return Nothing                   -- Nothing if empty
      _  -> do                               -- continue:
        let totalWeight = sum (map snd dis)  
        r <- getRandomR (0, totalWeight)     -- choose a number between 0 and the total weight
        let (chosen, rest) = pick r dis      -- find the corresponding tile and return the list without it
        put mz { discovered = rest }         -- update the maze with it
        return $ Just chosen                 -- return
  where
    -- finds the tile inside the corresponding weight interval - converts uniform choice into weighted choice
    pick :: Float -> [(Tile, Float)] -> ((Tile, Float), [(Tile, Float)])
    pick _ [] = error ""                    -- just for pattern matching exhaustion
    pick _ [t] = (t, [])
    pick x (t@(_,w):xs)
      | x <= w    = (t, xs)                 -- tile found
      | otherwise = 
          let (c, rest) = pick (x - w) xs   -- recursive call
          in (c, t:rest)

--- performs the Fisher-Yates shuffle on the provided list ---
shuffle :: MonadRandom m => [a] -> m [a]
shuffle [] = return []
shuffle xs = do
    i <- getRandomR (0, length xs - 1)   -- choose a random element
    let res = splitAt i xs               -- split the list alongside it
    case res of 
      (left, (a:right)) -> do
        rest <- shuffle (left ++ right)  -- shuffle the other elements
        return (a : rest)                -- append to the front
      (_, _) -> error ""                 -- just for pattern matching exhaustion

--- marks the tile at given location inside the maze grid as visited ---
markVisited :: Monad m => (Int, Int) -> MazeM m ()
markVisited pos = do
    mz <- get
    let g   = grid mz
        g'  = update2D pos (\t -> t { visited = True }) g
    put mz { grid = g' }

--- update the walls on the given tile and the tile in the given wall direction ---
carveWall :: Monad m => (Int, Int) -> WallDirection -> MazeM m ()
carveWall pos dir = do
    mz <- get
    let g   = grid mz
        g'  = update2D pos (\t -> t { walls = updateOnLookup dir (const False) (walls t) }) g
        g'' = update2D (move pos dir) (\t -> t { walls = updateOnLookup (opposite dir) (const False) (walls t) }) g'
    put mz { grid = g'' }

--- finds all possible nonvisited directions with existing tiles ---
possibleDirections :: Monad m => (Int, Int) -> MazeM m [WallDirection]
possibleDirections (x, y) = do
    mz <- get
    let dirs = [ dir | dir <- [WallUp, WallDown, WallLeft, WallRight],
            let (dx, dy) = offset dir
                neighbor = getTile mz (x + dx, y + dy),
            case neighbor of
                Just t  -> not (visited t)
                Nothing -> False
            ]
    return dirs

--- helper functor for updateing a 2D list at an index ---
update2D :: (Int, Int) -> (a -> a) -> [[a]] -> [[a]]
update2D (x, y) f matrix =
    take y matrix
    ++ [update1D x f (matrix !! y)]
    ++ drop (y+1) matrix

--- update a list at a given index ---
update1D :: Int -> (a -> a) -> [a] -> [a]
update1D i f row =
    take i row ++ [f (row !! i)] ++ drop (i+1) row

--- update the first occurence of a value associated to a given key ---
updateOnLookup :: Eq a => a -> (b -> b) -> [(a, b)] -> [(a, b)]
updateOnLookup _ _ [] = []
updateOnLookup key f ((k,v):xs)
    | key == k  = (k, f v) : xs
    | otherwise = (k, v) : updateOnLookup key f xs

-- randomly chooses a list element
randomChoice :: MonadRandom m => [a] -> m a
randomChoice xs = do
    idx <- getRandomR (0, length xs - 1)
    return (xs !! idx)

--- renders the maze into an ASCII art ---
printMaze :: Maze -> String
printMaze mz =
    let rows = grid mz
        bottomBorder = concat (replicate (2 * (width mz) + 1) "[]") ++ "\n"  -- close the maze at the bottom
        body = concatMap renderRow rows                                      -- rest is rendered row by row
    in body ++ bottomBorder
  where
    -- renders a row of the tile matrix
    renderRow :: [Tile] -> String
    renderRow row =
        let topWalls    = concatMap renderTop row ++ "[]\n"     -- render the top of each tile, close in on the right
            middleWalls = concatMap renderMiddle row ++ "[]\n"  -- render the middle (the bottom is rendered as top of the lower row)
        in topWalls ++ middleWalls

    -- render the top side of a tile
    renderTop :: Tile -> String
    renderTop tile =
        let topWall = if hasWall tile WallUp then "[]" else "  "
        in "[]" ++ topWall

    -- render the middle of a tile
    renderMiddle :: Tile -> String
    renderMiddle tile =
        let leftWall = if hasWall tile WallLeft then "[]" else "  "
            label    = cellLabel tile
        in leftWall ++ label

    -- renders the inside of the tile
    cellLabel :: Tile -> String
    cellLabel tile
      | position tile == start mz = "><"
      | position tile == end mz   = "<>"
      | otherwise                 = "  "

    -- helper deciding if a tile has a wall in a given direction
    hasWall :: Tile -> WallDirection -> Bool
    hasWall tile dir = maybe True id (lookup dir (walls tile))

-- helper to give the offset vector of each direction
offset :: WallDirection -> (Int, Int)
offset WallUp    = (0, -1)
offset WallDown  = (0, 1)
offset WallLeft  = (-1, 0)
offset WallRight = (1, 0)

-- helper to get the opposite wall direction
opposite :: WallDirection -> WallDirection
opposite WallDown = WallUp
opposite WallUp = WallDown
opposite WallLeft = WallRight
opposite WallRight = WallLeft

-- helper that adds position and a direction vector
move :: (Int, Int) -> WallDirection -> (Int, Int)
move (x, y) dir = let (dx, dy) = offset dir in (x + dx, y + dy)

-- safely gets a tile from the maze
getTile :: Maze -> (Int, Int) -> Maybe Tile
getTile mz (x, y)
  | x < 0 || x >= width mz = Nothing
  | y < 0 || y >= height mz = Nothing
  | otherwise = Just (tileAt mz (x, y))

-- just indexing wrapper (no edge checks)
tileAt :: Maze -> (Int, Int) -> Tile
tileAt mz (x, y) = (grid mz !! y) !! x

-- indexing wrapper in the monadic context (just reads from the state)
tileAtM :: Monad m => (Int, Int) -> MazeM m Tile
tileAtM pos = do
    mz <- get
    return $ tileAt mz pos
