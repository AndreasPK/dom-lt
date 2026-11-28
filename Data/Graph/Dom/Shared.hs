{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}

{- |
  Module      :  Data.Graph.Dom.Shared
  License     :  BSD3

  Some shared things from:
  * "Data.Graph.Dom"
  * "Data.Graph.Dom.SemiNCA"
  * "Data.Graph.Dom.CHKIterative"
-}
module Data.Graph.Dom.Shared (
   -- * Shared types
   Node, DNode, Path, Edge, Graph, Rooted, NodeMap
   -- * Safe map lookup and graph conversions
  ,(!), fromAdj, fromEdges, toAdj, toEdges, collectI, second
   -- * Trees
  ,tip, parents, ancestors, asGraph, asTree
   -- * Reversed graph
  ,predG
   -- * DFS renumbering
  ,Edges(..), DFS(..), dfsNum
   -- * Interface wrappers, parameterized on the variant's own idom/ipdom
  ,domTreeOf, domOf, rpddfsOf, pddfsOf
  ) where

import Data.Monoid (Monoid(..))
import Data.Tuple (swap)
import Data.Tree
import Data.List (foldl')
import Data.IntMap (IntMap)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IS

#if MIN_VERSION_containers(0, 5, 0)
import qualified Data.IntMap.Strict as IM
#else
import qualified Data.IntMap as IM
#endif

-----------------------------------------------------------------------------
type Node       = Int
-- | Dense node numbers after dfs renumbering
type DNode      = Int
type Path       = [Node]
type Edge       = (Node,Node)
type Graph      = IntMap IntSet
type Rooted     = (Node, Graph)
type NodeMap a  = IntMap a

-----------------------------------------------------------------------------
-- Interface wrappers, shared by all variants. Each takes the variant's
-- own idom/ipdom function as its first argument.

-- | /Dominator tree/ from an idom-like function.
domTreeOf :: (Rooted -> [(Node,Node)]) -> Rooted -> Tree Node
domTreeOf f a@(r,_) =
  let is = filter ((/=r).fst) (f a)
      tg = fromEdges (fmap swap is)
  in asTree (r,tg)

-- | /Dominators/ from an idom-like function.
domOf :: (Rooted -> [(Node,Node)]) -> Rooted -> [(Node, Path)]
domOf f = ancestors . domTreeOf f

-- | /Reverse post-dominated depth-first search/ from an ipdom-like function.
rpddfsOf :: (Rooted -> [(Node,Node)]) -> Rooted -> [Node]
rpddfsOf f = concat . levels . domTreeOf f

-- | /Post-dominated depth-first search/ from an ipdom-like function.
pddfsOf :: (Rooted -> [(Node,Node)]) -> Rooted -> [Node]
pddfsOf f = reverse . rpddfsOf f

-----------------------------------------------------------------------------
(!) :: Monoid a => IntMap a -> Int -> a
(!) g n = maybe mempty id (IM.lookup n g)

fromAdj :: [(Node, [Node])] -> Graph
fromAdj = IM.fromList . fmap (second IS.fromList)

fromEdges :: [Edge] -> Graph
fromEdges = collectI IS.union fst (IS.singleton . snd)

toAdj :: Graph -> [(Node, [Node])]
toAdj = fmap (second IS.toList) . IM.toList

toEdges :: Graph -> [Edge]
toEdges = concatMap (uncurry (fmap . (,))) . toAdj

predG :: Graph -> Graph
predG g = IM.unionWith IS.union (go g) g0
  where g0 = fmap (const mempty) g
        go = flip IM.foldrWithKey mempty (\i a m ->
                foldl' (\m p -> IM.insertWith mappend p
                                      (IS.singleton i) m)
                        m
                       (IS.toList a))

tip :: Tree a -> (a, [Tree a])
tip (Node a ts) = (a, ts)

parents :: Tree a -> [(a, a)]
parents (Node i xs) = p i xs
        ++ concatMap parents xs
  where p i = fmap (flip (,) i . rootLabel)

ancestors :: Tree a -> [(a, [a])]
ancestors = go []
  where go acc (Node i xs)
          = let acc' = i:acc
            in p acc' xs ++ concatMap (go acc') xs
        p is = fmap (flip (,) is . rootLabel)

asGraph :: Tree Node -> Rooted
asGraph t@(Node a _) = let g = go t in (a, fromAdj g)
  where go (Node a ts) = let as = (fst . unzip . fmap tip) ts
                          in (a, as) : concatMap go ts

asTree :: Rooted -> Tree Node
asTree (r,g) = let go a = Node a (fmap go ((IS.toList . f) a))
                   f = (g !)
            in go r

collectI :: (c -> c -> c)
        -> (a -> Int) -> (a -> c) -> [a] -> IntMap c
collectI (<>) f g
  = foldl' (\m a -> IM.insertWith (<>)
                                  (f a)
                                  (g a) m) mempty


-- | Edges between reachable nodes as depth-first numbers.
data Edges = ENil | ECons
  { e_target :: {-# UNPACK #-}!DNode  -- ^ target
  , e_src    :: {-# UNPACK #-}!DNode  -- ^ source
  , e_es     :: !Edges               -- ^ the edges seen so far
  }

-- | State of the numbering search.
data DFS = DFS
  { dfs_n        :: {-# UNPACK #-}!Int     -- nodes numbered so far
  , dfs_mapping  :: !(NodeMap DNode)       -- node -> its number
  , dfs_numbered :: ![Node]                -- the numbered nodes, last one first
  , dfs_parents  :: ![DNode]               -- their parents' numbers, same order
  , dfs_edges    :: !Edges                 -- the edges seen so far
  , dfs_edge_count :: {-# UNPACK #-}!Int     -- how many edges so far
  }

-- | This is part one in the paper.
--
-- * Number the nodes reachable from the root in depth-first preorder
-- * Create a spanning tree by recording the node through which a node
--   was reached first.
-- * DFS implicitly discards unreachable nodes
--
-- We start nodes at index 1, as 0 is used as a placeholder later on.
dfsNum :: Rooted -> DFS
dfsNum (r,g) = visit (DFS { dfs_n = 0, dfs_mapping = mempty, dfs_numbered = [], dfs_parents = [], dfs_edges = ENil, dfs_edge_count = 0 }) 0 r
  where
    visit d p v =
      let !i = dfs_n d + 1
      in IS.foldl' (edge i)
                   d{ dfs_n        = i
                    , dfs_mapping  = IM.insert v i (dfs_mapping d)
                    , dfs_numbered = v : dfs_numbered d
                    , dfs_parents  = p : dfs_parents d }
                   (g ! v)
    edge !i d w =
      case IM.lookup w (dfs_mapping d) of
        Just j  -> d{ dfs_edges = ECons j i (dfs_edges d)
                    , dfs_edge_count  = dfs_edge_count d + 1 }
        Nothing -> case visit d i w of
          d2 -> d2{ dfs_edges = ECons (dfs_n d + 1) i (dfs_edges d2)
                  , dfs_edge_count  = dfs_edge_count d2 + 1 }

second :: (b -> c) -> (a, b) -> (a, c)
second f (a, b) = (a, f b)
