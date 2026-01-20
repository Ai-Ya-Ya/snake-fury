{-# LANGUAGE BangPatterns #-}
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
import Data.Array (Array, elems, listArray, (//))
import qualified Data.Array as Array
import Data.Foldable (foldl', toList)

-- A point is just a tuple of integers.
type Point = (Int, Int)

-- | Cell types. We distinguish between Snake and SnakeHead
data CellType = Empty | Snake | SnakeHead | Apple deriving (Show, Eq)

-- | The board info is just a description of height and width.
data BoardInfo = BoardInfo {height :: Int, width :: Int} deriving (Show, Eq)

type Board =
  -- | The board is an Array indexed by points with elements of type CellType
  Array Point CellType

{- | A delta is a small change in the board at some points. For example [((2,2), SnakeHead), ((2,1), Empty)]
  would represent the change "cell (2,2) should change to become the SnakeHead and cell (2,1) should change by an empty cell"
-}
type DeltaBoard = [(Point, CellType)]

{- | The render message represent all message the GameState can send to the RenderState
  Right now Possible messages are a RenderBoard with a payload indicating which cells change
  or a GameOver message.
-}
data RenderMessage = RenderBoard DeltaBoard | IncrementScore | GameOver deriving (Show)

-- | The RenderState contains the board and if the game is over or not.
data RenderState = RenderState {board :: Board, gameOver :: Bool, score :: Int} deriving (Show)

-- | Given The board info, this function should return a board with all Empty cells
emptyGrid :: BoardInfo -> Board
emptyGrid (BoardInfo height width) = Array.array ((1, 1), (height, width)) [((y, x), Empty) | y <- [1 .. height], x <- [1 .. width]]

{-
This is a test for emptyGrid. It should return
array ((1,1),(2,2)) [((1,1),Empty),((1,2),Empty),((2,1),Empty),((2,2),Empty)]
-}
-- >>> emptyGrid (BoardInfo 2 2)

-- | Given BoardInfo, initial point of snake and initial point of apple, builds a board
buildInitialBoard ::
  -- | Board size
  BoardInfo ->
  -- | initial point of the snake
  Point ->
  -- | initial Point of the apple
  Point ->
  RenderState
buildInitialBoard boardInfo snakePos applePos = RenderState{board = board, gameOver = False, score = 0}
 where
  board = (emptyGrid boardInfo) // [(snakePos, SnakeHead), (applePos, Apple)]

{-
This is a test for buildInitialBoard. It should return
RenderState {board = array ((1,1),(2,2)) [((1,1),SnakeHead),((1,2),Empty),((2,1),Empty),((2,2),Apple)], gameOver = False}
-}
-- >>> buildInitialBoard (BoardInfo 2 2) (1,1) (2,2)

-- | Given tye current render state, and a message -> update the render state
updateRenderState :: RenderState -> RenderMessage -> RenderState
updateRenderState renderState@(RenderState{board = _, gameOver = True, score = _}) _ = renderState
updateRenderState renderState GameOver = RenderState{board = board renderState, gameOver = True, score = score renderState}
updateRenderState RenderState{board = board, gameOver = gameOver, score = score} (RenderBoard deltaBoard) = RenderState{board = board // deltaBoard, gameOver = gameOver, score = score}
updateRenderState RenderState{board = board, gameOver = gameOver, score = score} IncrementScore = RenderState{board = board, gameOver = gameOver, score = score + 1}

updateMessages :: RenderState -> [RenderMessage] -> RenderState
updateMessages = foldr (flip updateRenderState)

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
ppCell :: CellType -> String
ppCell cell = case cell of
  Empty -> "- "
  Snake -> "0 "
  SnakeHead -> "$ "
  Apple -> "X "

-- dependent on string length of ppCell above
addNewline :: Int -> String -> String
addNewline n "" = ""
addNewline n str = (take nChars str ++ "\n") ++ addNewline n (drop nChars str) where nChars = n * length (ppCell Empty)

renderHelper :: BoardInfo -> Board -> String
renderHelper (BoardInfo height width) board = addNewline width $ concat $ Data.Foldable.toList $ fmap ppCell board

{- | convert the RenderState in a String ready to be flushed into the console.
  It should return the Board with a pretty look. If game over, return the empty board.
-}
render :: BoardInfo -> RenderState -> String
render boardInfo RenderState{board = _, gameOver = True} = renderHelper boardInfo (emptyGrid boardInfo)
render boardInfo RenderState{board = board, gameOver = False} = renderHelper boardInfo board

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
