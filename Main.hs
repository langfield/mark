{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE TupleSections #-}
module Main where

import Control.Monad
import Control.Arrow hiding (loop, left, right)
import Control.Concurrent
import Control.Applicative
import Control.Monad.Combinators.Expr

import System.IO
import System.IO.Unsafe
import System.Process

import Data.List
import Data.List.NonEmpty (NonEmpty (..), (<|))

import Data.Functor
import Data.Functor.Identity (Identity (..))

import Data.Set (Set)
import Data.Char
import Data.Void (Void)
import Data.Heap (Heap, Entry (..))
import Data.Tuple
import Data.Maybe
import Data.Array
import Data.Graph hiding (Tree (..), dfs)
import Data.Vector (Vector)
import Data.Monoid
import Data.Function
import Data.MemoTrie
import Data.Sequence (Seq (..), (|>))
import Data.Map.Strict (Map)
import Data.Tree.Pretty
import Data.Containers.ListUtils

import Algebra.Graph.AdjacencyMap hiding (tree)
import Algebra.Graph.AdjacencyMap.Algorithm hiding (bfs, dfs)

import Numeric.Natural

import Text.Read (readMaybe)
import Text.Megaparsec
import Text.Megaparsec.Char

import Test.Hspec
import Test.Hspec.Core.Runner

import Test.LeanCheck.Instances ()

import Test.QuickCheck
import Test.QuickCheck.Instances ()

import qualified Data.Set as S
import qualified Data.Tree as T
import qualified Data.Heap as H
import qualified Data.Graph as G
import qualified Data.Vector as V
import qualified Data.Sequence as SEQ
import qualified Data.Foldable1 as F1
import qualified Data.Map.Strict as M
import qualified Data.List.NonEmpty as NE
import qualified Test.Hspec.LeanCheck as LC
import qualified Text.Megaparsec.Char.Lexer as L

import Debug.Trace (trace)

import Lexer (lexer)
import Parser (parser)

type Handles = (Handle,Handle,Handle)
type RoseTree = T.Tree

trace' :: Show a => String -> a -> a
trace' s x = trace (s ++ ": " ++ show x) x

read' :: Read a => String -> a
read' x = fromMaybe (error $ "read failed: " ++ x) (readMaybe x)

sed :: String -> String -> String
sed pat = unsafePerformIO . readProcess "sed" ["-E", pat]

setup :: IO Handles
setup = do
  (hi,ho,he,_) <- runInteractiveCommand "python3 a.py"
  hSetBuffering hi NoBuffering
  _ <- forkIO $ do
    errContents <- hGetContents he
    hPutStrLn stderr ("\n" ++ errContents)
  pure (hi,ho,he)

-- Trees ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

-- | Binary tree.
data Tree a = Nil | Node a (Tree a) (Tree a)
  deriving (Eq, Ord, Read, Show)

-- | Singleton tree.
leaf :: a -> Tree a
leaf x = Node x Nil Nil

-- | A 'fill-in-at-the-end' version of `zipWith`.
zipWith' :: (a -> a -> a) -> [a] -> [a] -> [a]
zipWith' _ xs [] = xs
zipWith' _ [] xs = xs
zipWith' f (x:xs) (y:ys) = f x y : zipWith' f xs ys

inorder :: Tree a -> [a]
inorder Nil = []
inorder (Node x l r) = inorder l ++ [x] ++ inorder r

postorder :: Tree a -> [a]
postorder Nil = []
postorder (Node x l r) = postorder l ++ postorder r ++ [x]

preorder :: Tree a -> [a]
preorder Nil = []
preorder (Node x l r) = x : (preorder l ++ preorder r)

levelorder :: Tree a -> [[a]]
levelorder Nil = []
levelorder (Node a l r) = [a] : zipWith' (++) (levelorder l) (levelorder r)

-- | Python-parseable serialization of a binary tree.
serialize :: Show a => Tree a -> String
serialize Nil          = "None"
serialize (Node x l r) = concat ["TreeNode(", show x, ",", serialize l, ",", serialize r, ")"]

-- | Arbitrary binary trees.
instance Arbitrary a => Arbitrary (Tree a) where
   arbitrary = frequency [
       (3, pure Nil)
     , (1, Node <$> arbitrary <*> arbitrary <*> arbitrary)
     ]

-- | Infinite streams.
data SS a = a :< SS a
infixr 5 :<

-- | Binary tree (possibly non-complete) from breadth-first traversal.
bft :: [Maybe a] -> Tree a
bft xs = tree
  where
    tree :< subtrees = go xs subtrees

    go :: [Maybe a] -> SS (Tree a) -> SS (Tree a)
    go (Nothing : as) ys = Nil          :< go as ys
    go (Just a  : as) ys = Node a b1 b2 :< go as bs
      where
        {-# NOINLINE b2bs #-}
        b1 :< b2bs = ys
        b2 :< bs = b2bs
    go [] _ = fix (Nil :<)

-- | Parse a leetcode-style list representation of a binary tree.
parseTree :: Read a => String -> Tree a
parseTree = bft . read' . sed "s/null/Nothing/g ; s/([0-9]+)/Just \\1/g"

-- | Rose tree from binary tree.
toRose :: Tree a -> Maybe (RoseTree a)
toRose Nil          = Nothing
toRose (Node x l r) = Just (T.Node x (catMaybes [toRose l, toRose r]))

-- | Convert values of a rose tree to strings.
stringify :: Show a => RoseTree a -> RoseTree String
stringify (T.Node x children) = T.Node (show x) (map stringify children)

-- | Pretty print a binary tree.
display :: Show a => Tree a -> String
display tree = maybe "" (drawVerticalTree . stringify) (toRose tree)

-- Search ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

-- | Shortcut for @'dfsOn' 'id'@
dfs :: Ord a => (a -> [a]) -> a -> [a]
dfs = dfsOn id
{-# INLINE dfs #-}

-- | Shortcut for @'dfsOnN' 'id'@
dfsN :: Ord a => (a -> [a]) -> [a] -> [a]
dfsN = dfsOnN id
{-# INLINE dfsN #-}

-- | Depth-first search.
--
-- Generates the list of unique visited states from a
-- given starting state. States are unique up to the
-- characterizing function.
dfsOn ::
  Ord r =>
  (a -> r)   {- ^ state characterization              -} ->
  (a -> [a]) {- ^ successors function                 -} ->
  a          {- ^ initial state                       -} ->
  [a]        {- ^ visited states in depth-first order -}
dfsOn rep next start = dfsOnN rep next [start]
{-# INLINE dfsOn #-}

-- | Depth-first search.
--
-- Generates the list of unique visited states from a
-- given starting state. States are unique up to the
-- characterizing function.
dfsOnN ::
  Ord r =>
  (a -> r)   {- ^ state characterization              -} ->
  (a -> [a]) {- ^ successors function                 -} ->
  [a]        {- ^ initial states                      -} ->
  [a]        {- ^ visited states in depth-first order -}
dfsOnN rep next = loop S.empty
  where
    loop _ [] = []
    loop !seen (x:xs)
      | S.member r seen =     loop seen xs
      | otherwise       = x : loop seen1 (next x ++ xs)
      where
        r     = rep x
        seen1 = S.insert r seen

-- | Shortcut for @'bfsOn' 'id'@
bfs :: Ord a => (a -> [a]) -> a -> [a]
bfs = bfsOn id
{-# INLINE bfs #-}

-- | Shortcut for @'bfsOnN' 'id'@
bfsN :: Ord a => (a -> [a]) -> [a] -> [a]
bfsN = bfsOnN id
{-# INLINE bfsN #-}

-- | Enumerate the reachable states in breadth-first order
-- given a successor state function and initial state.
--
-- States are compared for equality using the representative
-- function. If the representatives are equal the state is
-- considered already visited.
{-# INLINE [0] bfsOn #-}
bfsOn ::
  Ord r =>
  (a -> r)   {- ^ representative function   -} ->
  (a -> [a]) {- ^ successor state generator -} ->
  a          {- ^ initial state             -} ->
  [a]        {- ^ reachable states          -}
bfsOn rep next start = bfsOnN rep next [start]

-- | Generalization of 'bfsOn' allowing multiple
-- initial states to be considered.
bfsOnN ::
  Ord r =>
  (a -> r)   {- ^ representative function   -} ->
  (a -> [a]) {- ^ successor state generator -} ->
  [a]        {- ^ initial states            -} ->
  [a]        {- ^ reachable states          -}
bfsOnN rep next start = loop S.empty (SEQ.fromList start)
  where
    loop _ Empty = []
    loop !seen (x :<| q)
        | S.member r seen =     loop seen  q
        | otherwise       = x : loop seen' q'
        where
          r     = rep x
          seen' = S.insert r seen
          q'    = foldl' (|>) q (next x)
{-# INLINE [0] bfsOnN #-}

-- Two pointers ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

type I a = (Int, a)
data Step = L | R | Stop deriving (Eq, Show)
data Direction = Converge | Race deriving (Eq, Show)

-- | Most general version of the two-pointer algorithm. Supports iterating in
-- either direction along two foldables of possibly different lengths.
twoptr
  :: Show b
  => Direction
  -> (I a -> Maybe (I a) -> b -> b)
  -> (I a -> Maybe (I a) -> b -> b)
  -> (I a -> I a -> b -> Step)
  -> (I a -> I a -> b -> c)
  -> (b -> c)
  -> b
  -> [a]
  -> c
twoptr direction left right step halt finish state xs =
  case direction of
    Race     -> go state as as
    Converge -> go state as (reverse as)
  where
    as = zip [0..] xs
    go b []     []     = finish b
    go b (l:ls) []     = go (left  l Nothing b) ls []
    go b []     (r:rs) = go (right r Nothing b) [] rs
    go b (l:ls) (r:rs) =
      case step l r b of
        L    -> go (left  l (Just r) b) ls (r:rs)
        R    -> go (right r (Just l) b) (l:ls) rs
        Stop -> halt l r b

-- Solution ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

-- SELECT col1, col2, col3 FROM table
-- SELECT * FROM table

calculate :: [String] -> IO ()
calculate [s] = print . parser . lexer $ s
calculate args = error $ "bad args: " ++ show args

solution :: a -> a
solution = undefined

-- Tests ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~

main :: IO ()
main = do
  hspecWith defaultConfig {configFailFast = True} $ do
    describe "solution" $ do

      it "handles example 1" $ do
        True `shouldBe` False

      it "handles example 2" $ do
        True `shouldBe` False
