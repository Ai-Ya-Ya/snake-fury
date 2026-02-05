{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}

{- |
This module defines the board. A board is an array of CellType elements indexed by a tuple of ints: the height and width.

for example, The following array represents a 3 by 4 board (left top corner is (1,1); right bottom corner is (3,4)) with a snake at
(2, 2) and (2, 3) and an apple at (3,4)

< ((1,1) : Empty), ((1,2) : Empty), ((1,3) : Empty),     ((1,2) : Empty)
, ((2,1) : Empty), ((2,2) : Snake)  ((2,3) : SnakeHead)  ((2,4) : Empty)
, ((3,1) : Empty), ((3,2) : Empty), ((3,3) : Empty),     ((3,4) : Apple) >

Which would look like this:

- - - -
- 0 $ -
- - - X
-}
module RenderState where

-- This are all imports you need. Feel free to import more things.

import qualified Control.Arrow as Array
import Control.Monad (foldM)
import Control.Monad.Reader (MonadReader, ReaderT (runReaderT), ask, asks)
import Control.Monad.State.Strict (
  MonadState,
  StateT (StateT),
  evalState,
  get,
  put,
  runState,
 )
import Control.Monad.Trans (lift)
import Data.Array (Array, elems, listArray, (//))
import qualified Data.Array as Array
import qualified Data.ByteString.Builder as BS (Builder, byteString, intDec)
import qualified Data.ByteString.Char8 as BS8 (replicate)
import Data.Foldable (foldl', toList)
import qualified Data.String as B

-- A point is just a tuple of integers.
type Point = (Int, Int)

-- | Cell types. We distinguish between Snake and SnakeHead
data CellType = Empty | Snake | SnakeHead | Apple deriving (Show, Eq)

-- | The board info is just a description of height and width.
data BoardInfo = BoardInfo {height :: Int, width :: Int} deriving (Show, Eq)

type Board =
  Array Point CellType
  -- ^ The board is an Array indexed by points with elements of type CellType

{- | A delta is a small change in the board at some points. For example [((2,2), SnakeHead), ((2,1), Empty)]
  would represent the change "cell (2,2) should change to become the SnakeHead and cell (2,1) should change by an empty cell"
-}
type DeltaBoard = [(Point, CellType)]

{- | The render message represent all message the GameState can send to the RenderState
  Right now Possible messages are a RenderBoard with a payload indicating which cells change
  or a GameOver message.
-}
data RenderMessage = RenderBoard DeltaBoard | IncrementScore | GameOver
  deriving (Show)

-- | The RenderState contains the board and if the game is over or not.
data RenderState = RenderState {board :: Board, gameOver :: Bool, score :: Int}
  deriving (Show)

newtype RenderStep m a = RenderStep {runRenderStep :: ReaderT BoardInfo (StateT RenderState m) a}
  deriving
    (Functor, Applicative, Monad, MonadState RenderState, MonadReader BoardInfo)

-- | Given The board info, this function should return a board with all Empty cells
emptyGrid :: BoardInfo -> Board
emptyGrid (BoardInfo height width) =
  Array.array
    ((1, 1), (height, width))
    [((y, x), Empty) | y <- [1 .. height], x <- [1 .. width]]

{-
This is a test for emptyGrid. It should return
array ((1,1),(2,2)) [((1,1),Empty),((1,2),Empty),((2,1),Empty),((2,2),Empty)]
-}
-- >>> emptyGrid (BoardInfo 2 2)

-- | Given BoardInfo, initial point of snake and initial point of apple, builds a board
buildInitialBoard
  :: BoardInfo
  -- ^ Board size
  -> Point
  -- ^ initial point of the snake
  -> Point
  -- ^ initial Point of the apple
  -> RenderState
buildInitialBoard boardInfo snakePos applePos = RenderState {board = board, gameOver = False, score = 0}
 where
  board = emptyGrid boardInfo // [(snakePos, SnakeHead), (applePos, Apple)]

{-
This is a test for buildInitialBoard. It should return
RenderState {board = array ((1,1),(2,2)) [((1,1),SnakeHead),((1,2),Empty),((2,1),Empty),((2,2),Apple)], gameOver = False}
-}
-- >>> buildInitialBoard (BoardInfo 2 2) (1,1) (2,2)

-- | Given the current render state, and a message -> update the render state
updateRenderState
  :: (MonadState RenderState m) => RenderMessage -> m ()
updateRenderState GameOver = do
  renderState <- get
  put renderState {gameOver = True}
updateRenderState IncrementScore = do
  renderState <- get
  put renderState {score = score renderState + 1}
updateRenderState (RenderBoard deltaBoard) = do
  renderState <- get
  put renderState {board = board renderState // deltaBoard}

-- updateRenderState renderState@(RenderState {board = _, gameOver = True, score = _}) _ = renderState
-- updateRenderState renderState GameOver =
-- RenderState
-- { board = board renderState
-- , gameOver = True
-- , score = score renderState
-- }
-- updateRenderState RenderState {board = board, gameOver = gameOver, score = score} (RenderBoard deltaBoard) =
-- RenderState {board = board // deltaBoard, gameOver = gameOver, score = score}
-- updateRenderState RenderState {board = board, gameOver = gameOver, score = score} IncrementScore =
-- RenderState {board = board, gameOver = gameOver, score = score + 1}

updateMessages :: (MonadState RenderState m) => [RenderMessage] -> m ()
updateMessages = foldM (\_ msg -> updateRenderState msg) ()

{-
This is a test for updateRenderState

message1 should return:
RenderState {board = array ((1,1),(2,2)) [((1,1),Empty),((1,2),SnakeHead),((2,1),Apple),((2,2),Apple)], gameOver = False}

message2 should return:
RenderState {board = array ((1,1),(2,2)) [((1,1),SnakeHead),((1,2),Empty),((2,1),Empty),((2,2),Apple)], gameOver = True}
-}
-- >>> initial_board =  buildInitialBoard (BoardInfo 2 2) (1,1) (2,2)
-- >>> message1 = RenderBoard [((1,2), SnakeHead), ((2,1), Apple), ((1,1), Empty)]
-- >>> message2 = GameOver
-- >>> updateRenderState initial_board message1
-- >>> updateRenderState initial_board message2

{- | Provisional Pretty printer
  For each cell type choose a string to representing.
  a good option is
    Empty -> "- "
    Snake -> "0 "
    SnakeHead -> "$ "
    Apple -> "X "
  In other to avoid shrinking, I'd recommend to use some charachter followed by an space.
-}
ppCell :: CellType -> BS.Builder
ppCell cell = case cell of
  Empty -> "- "
  Snake -> "0 "
  SnakeHead -> "$ "
  Apple -> "X "

padLeft :: Int -> Int -> BS.Builder
padLeft width n = BS.byteString (BS8.replicate padding ' ') <> BS.intDec n
 where
  padding = max 0 (width - (length . show) n)

ppScore :: Int -> BS.Builder
ppScore score = "\n" <> stars <> "\n" <> levelRow <> "\n" <> scoreRow <> "\n" <> stars
 where
  width = 2
  level = 1 + min score 50 `quot` 10
  starOpen = "* "
  levelStr = "Level: "
  scoreStr = "Score: "
  starClose = " *"
  levelRow = starOpen <> levelStr <> padLeft width level <> starClose
  scoreRow = starOpen <> scoreStr <> padLeft width score <> starClose
  stars = BS.byteString $ BS8.replicate (2 + 7 + width + 2) '*' -- screw programatically getting those lengths

renderStep
  :: (MonadState RenderState m, MonadReader BoardInfo m)
  => [RenderMessage] -> m BS.Builder
renderStep msgs = do
  updateMessages msgs
  boardInfo <- ask
  RenderState {board = board, gameOver = gameOver, score = score} <- get
  let renderedBoard =
        snd $
          foldr
            ( ( \cell (count, acc) ->
                  ( count + 1
                  , (if (count + 1) `mod` width boardInfo == 0 then "\n" else mempty) <> cell <> acc
                  )
              )
                . ppCell
            )
            (0, "")
            (if gameOver then emptyGrid boardInfo else board)
  return $ ppScore score <> "\n" <> renderedBoard

{- | convert the RenderState in a BS.Builder ready to be flushed into the console.
  It should return the Board with a pretty look. If game over, return the empty board.
-}
render
  :: (Monad m)
  => [RenderMessage] -> BoardInfo -> RenderState -> m (BS.Builder, RenderState)
render msgs boardInfo = return . runState (runReaderT (renderStep msgs) boardInfo)

{-
This is a test for render. It should return:
"- - - - \n- 0 $ - \n- - - X \n"

Notice, that this depends on what you've chosen for ppCell
-}
-- >>> board = listArray ((1,1), (3,4)) [Empty, Empty, Empty, Empty, Empty, Snake, SnakeHead, Empty, Empty, Empty, Empty, Apple]
-- >>> board_info = BoardInfo 3 4
-- >>> render_state = RenderState board  False
-- >>> render board_info render_state
-- "- - - - \n- 0 $ - \n- - - X \n"
