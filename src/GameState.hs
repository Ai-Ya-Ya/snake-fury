{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiParamTypeClasses #-}

{- |
This module defines the logic of the game and the communication with the `Board.RenderState`
-}
module GameState where

-- These are all the import. Feel free to use more if needed.
import Control.Monad (unless)
import Control.Monad.Reader (
  MonadReader (local),
  ReaderT (runReaderT),
  ask,
  runReader,
 )
import Control.Monad.State.Strict (
  MonadState (state),
  StateT (StateT),
  get,
  gets,
  modify,
  put,
  runState,
 )
import Control.Monad.Trans.Class (lift)
import Data.Array (Ix (range))
import Data.Maybe (isJust)
import Data.Sequence (Seq (..))
import qualified Data.Sequence as S
import Debug.Trace (trace, traceShowId)
import RenderState (BoardInfo (..), DeltaBoard, Point)
import qualified RenderState as Board
import qualified RenderState as RenderBoard
import System.Random (Random (randomR), RandomGen (split), StdGen, uniformR)

-- The movement is one of this.
data Movement = North | South | East | West deriving (Show, Eq)

{- | The snakeSeq is a non-empty sequence. It is important to use precise types in Haskell
In first sight we'd define the snake as a sequence, but If you think carefully, an empty
sequence can't represent a valid Snake, therefore we must use a non empty one.
You should investigate about Seq type in haskell and we it is a good option for our porpouse.
-}
data SnakeSeq = SnakeSeq {snakeHead :: Point, snakeBody :: Seq Point}
  deriving (Show, Eq)

-- | The are two kind of events, a `ClockEvent`, representing movement which is not force by the user input, and `UserEvent` which is the opposite.
data Event = Tick | UserEvent Movement deriving (Show, Eq)

{- | The GameState represents all important bits in the game. The Snake, The apple, the current direction of movement and
a random seed to calculate the next random apple.
-}
data GameState = GameState
  { snakeSeq :: SnakeSeq
  , applePosition :: Point
  , movement :: Movement
  , randomGen :: StdGen
  }
  deriving (Show, Eq)

newtype GameStep m a = GameStep {runGameStep :: ReaderT BoardInfo (StateT GameState m) a}
instance (Functor m) => Functor (GameStep m) where
  fmap f (GameStep a) = GameStep $ fmap f a
instance (Monad m) => Applicative (GameStep m) where
  pure a = GameStep $ pure a
  liftA2 f (GameStep a) (GameStep b) = GameStep $ liftA2 f a b
instance (Monad m) => Monad (GameStep m) where
  (GameStep a) >>= f = GameStep $ a >>= \res -> runGameStep (f res)
instance (Monad m) => MonadState GameState (GameStep m) where
  state f = GameStep $ lift (StateT $ return . f)
instance (Monad m) => MonadReader BoardInfo (GameStep m) where
  local f (GameStep a) = GameStep $ local f a
  ask = GameStep ask

-- This is the class of type which you can access a field of type GameState.
class HasGameState state where
  getGameState :: state -> GameState
  setGameState :: state -> GameState -> state

-- | This function should calculate the opposite movement.
opositeMovement :: Movement -> Movement
opositeMovement North = South
opositeMovement South = North
opositeMovement East = West
opositeMovement West = East

-- >>> opositeMovement North == South
-- >>> opositeMovement South == North
-- >>> opositeMovement East == West
-- >>> opositeMovement West == East

{- | Purely creates a random point within the board limits
You should take a look to System.Random documentation.
Also, in the import list you have all relevant functions.
-}
makeRandomPoint
  :: (MonadState s m, HasGameState s, MonadReader BoardInfo m) => m Point
makeRandomPoint = do
  BoardInfo height width <- ask
  state <- get
  let gameState = getGameState state
  let (x, gen1) = randomR (1, height) $ randomGen gameState
      (y, gen2) = randomR (1, width) gen1
  put $ setGameState state $ gameState {randomGen = gen2}
  return (x, y)

{-
We can't test makeRandomPoint, because different implementation may lead to different valid result.
-}

-- | Check if a point is in the snake
inSnake :: Point -> SnakeSeq -> Bool
inSnake pos (SnakeSeq snakeHead snakeBody)
  | pos == snakeHead = True
  | otherwise = pos `elem` snakeBody

{-
This is a test for inSnake. It should return
True
True
False
-}
-- >>> snake_seq = SnakeSeq (1,1) (Data.Sequence.fromList [(1,2), (1,3)])
-- >>> inSnake (1,1) snake_seq
-- >>> inSnake (1,2) snake_seq
-- >>> inSnake (1,4) snake_seq

{- | Positive mod: the typical modulus operator is Z -> {0, 1, ..., n - 1}.
The positive mod will map Z -> {1, ..., n} instead.
-}
pmod :: Int -> Int -> Int
pmod n m
  | modded == 0 = m
  | otherwise = modded
 where
  modded = n `mod` m

{- | Calculates de new head of the snake. Considering it is moving in the current direction
Take into acount the edges of the board
-}
nextHead :: BoardInfo -> GameState -> Point
nextHead (BoardInfo height _) (GameState (SnakeSeq (y, x) _) _ North _) = ((y - 1 + height) `pmod` height, x)
nextHead (BoardInfo height _) (GameState (SnakeSeq (y, x) _) _ South _) = ((y + 1 + height) `pmod` height, x)
nextHead (BoardInfo _ width) (GameState (SnakeSeq (y, x) _) _ East _) = (y, (x + 1 + width) `pmod` width)
nextHead (BoardInfo _ width) (GameState (SnakeSeq (y, x) _) _ West _) = (y, (x - 1 + width) `pmod` width)

{-
This is a test for nextHead. It should return
True
True
True
-}
-- >>> snake_seq = SnakeSeq (1,1) (Data.Sequence.fromList [(1,2), (1,3)])
-- >>> apple_pos = (2,2)
-- >>> board_info = BoardInfo 4 4
-- >>> game_state1 = GameState snake_seq apple_pos West (System.Random.mkStdGen 1)
-- >>> game_state2 = GameState snake_seq apple_pos South (System.Random.mkStdGen 1)
-- >>> game_state3 = GameState snake_seq apple_pos North (System.Random.mkStdGen 1)
-- >>> nextHead board_info game_state1 == (1,4)
-- >>> nextHead board_info game_state2 == (2,1)
-- >>> nextHead board_info game_state3 == (4,1)

-- | Calculates a new random apple, avoiding creating the apple in the same place, or in the snake body
newApple :: (MonadState s m, HasGameState s, MonadReader BoardInfo m) => m Point
newApple = do
  candidateApple <- makeRandomPoint
  state <- get
  let gameState = getGameState state
  if candidateApple /= applePosition gameState
    && not (candidateApple `inSnake` snakeSeq gameState)
    then do
      put $ setGameState state $ gameState {applePosition = candidateApple}
      return candidateApple
    else newApple

{- We can't test this function because it depends on makeRandomPoint -}

extendSnake
  :: (MonadState s m, HasGameState s, MonadReader BoardInfo m)
  => Point -> m RenderState.DeltaBoard
extendSnake nextMove = do
  nextApple <- newApple
  state <- get
  let gameState = getGameState state
  let SnakeSeq snakeHead snakeBody = snakeSeq gameState
  put $
    setGameState state $
      gameState {snakeSeq = SnakeSeq nextMove $ snakeHead :<| snakeBody}
  return
    [ (nextMove, Board.SnakeHead)
    , (snakeHead, Board.Snake)
    , (nextApple, Board.Apple)
    ]

displaceSnake
  :: (MonadState s m, HasGameState s, MonadReader BoardInfo m)
  => Point -> m RenderBoard.DeltaBoard
displaceSnake nextMove = do
  state <- get
  let gameState = getGameState state
  case snakeSeq gameState of
    SnakeSeq snakeHead Empty -> do
      put $ setGameState state $ gameState {snakeSeq = SnakeSeq nextMove Empty}
      return [(nextMove, Board.SnakeHead), (snakeHead, Board.Empty)]
    SnakeSeq snakeHead (snakeTorso :|> snakeTail) -> do
      put $
        setGameState state $
          gameState {snakeSeq = SnakeSeq nextMove $ snakeHead :<| snakeTorso}
      return
        [ (nextMove, Board.SnakeHead)
        , (snakeHead, Board.Snake)
        , (snakeTail, Board.Empty)
        ]

{- | Moves the snake based on the current direction. It sends the adequate RenderMessage
Notice that a delta board must include all modified cells in the movement.
For example, if we move between this two steps
- - - -          - - - -
- 0 $ -    =>    - - 0 $
- - - -    =>    - - - -
- - - X          - - - X
We need to send the following delta: [((2,2), Empty), ((2,3), Snake), ((2,4), SnakeHead)]

Another example, if we move between this two steps
- - - -          - - - -
- - - -    =>    - X - -
- - - -    =>    - - - -
- 0 $ X          - 0 0 $
We need to send the following delta: [((2,2), Apple), ((4,3), Snake), ((4,4), SnakeHead)]
-}
step
  :: (MonadState s m, HasGameState s, MonadReader BoardInfo m)
  => m [Board.RenderMessage]
step = do
  state <- get
  let gameState = getGameState state
  boardInfo <- ask
  if validNextHead boardInfo gameState
    then
      let nextMove = nextHead boardInfo gameState
          ateApple = nextMove == applePosition gameState
       in do
            delta <- (if ateApple then extendSnake else displaceSnake) nextMove
            return (Board.RenderBoard delta : [Board.IncrementScore | ateApple])
    else return [Board.GameOver]

move
  :: (MonadReader BoardInfo m, MonadState state m, HasGameState state)
  => Event -> m [Board.RenderMessage]
move Tick = step
move (UserEvent m) = do
  state <- get
  let gameState = getGameState state
  unless
    (movement gameState == opositeMovement m)
    (put $ setGameState state $ gameState {movement = m})
  step

{- | Checks if the next move is a valid one
move is invalid if it is inside the snake, apparently you can teleport between walls in this version
although...I'm not sure if you can kill yourself by eating an apple
-}
validNextHead :: BoardInfo -> GameState -> Bool
validNextHead boardInfo@(BoardInfo height width) gameState@(GameState snakeSeq _ _ _) =
  let candidateNextHead = nextHead boardInfo gameState
   in not $ candidateNextHead `inSnake` snakeSeq

-- validNextHead boardInfo@(BoardInfo height width) gameState@(GameState snakeSeq _ _ _) = let candidateNextHead@(y, x) = nextHead boardInfo gameState in if y == height || x == width || candidateNextHead `inSnake` snakeSeq then False else True

{- | moves snake one unit in specified direction
moveSnake :: SnakeSeq -> Movement -> SnakeSeq
moveSnake (SnakeSeq snakeHead snakeBody) movement = SnakeSeq (movePoint snakeHead movement) (fmap (movePoint movement) snakeBody)
-}

{- | moves point one unit in specified direction
movePoint :: Movement -> Point -> Point
movePoint movement (y, x) = case movement of
North -> (y - 1, x)
South -> (y + 1, x)
East -> (y, x - 1)
West -> (y, x + 1)
-}

{- This is a test for move. It should return

RenderBoard [((1,4),SnakeHead),((1,1),Snake),((1,3),Empty)]
RenderBoard [((2,1),SnakeHead),((1,1),Snake),((3,1),Apple)] ** your Apple might be different from mine
RenderBoard [((4,1),SnakeHead),((1,1),Snake),((1,3),Empty)]

-}

-- >>> snake_seq = SnakeSeq (1,1) (Data.Sequence.fromList [(1,2), (1,3)])
-- >>> apple_pos = (2,1)
-- >>> board_info = BoardInfo 4 4
-- >>> game_state1 = GameState snake_seq apple_pos West (System.Random.mkStdGen 1)
-- >>> game_state2 = GameState snake_seq apple_pos South (System.Random.mkStdGen 1)
-- >>> game_state3 = GameState snake_seq apple_pos North (System.Random.mkStdGen 1)
-- >>> fst $ move board_info game_state1
-- >>> fst $ move board_info game_state2
-- >>> fst $ move board_info game_state3
