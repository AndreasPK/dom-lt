{-# LANGUAGE BangPatterns, FlexibleContexts #-}

{- |
  Module      :  Data.Graph.Dom.CHKIterative
  License     :  BSD3

  Disclaimer: The implementation is LLM derived based on the paper:

  The iterative dominator algorithm of Cooper, Harvey and Kennedy.

    \[1\] Cooper, Harvey, Kennedy,
      /A Simple, Fast Dominance Algorithm/, 2001.


-}
module Data.Graph.Dom.CHKIterative (idom, ipdom, domTree, pdomTree, dom, pdom, pddfs, rpddfs) where

import Data.Graph.Dom (Rooted, Node, Path, Graph, asTree, fromEdges, ancestors)
import Data.Tree (Tree, levels)
import Data.Tuple (swap)

import qualified Data.IntSet as IS
import qualified Data.IntMap.Strict as IM

import Control.Monad.ST
import Data.Array.ST (STUArray)
import Data.Array.Base (unsafeNewArray_, unsafeRead, unsafeWrite)

-----------------------------------------------------------------------------

-- | Immediate dominators, same contract as 'Data.Graph.Dom.idom'.
idom :: Rooted -> [(Node,Node)]
idom rg = runST (idomST rg)

-- | Immediate post-dominators, same contract as 'Data.Graph.Dom.ipdom'.
ipdom :: Rooted -> [(Node,Node)]
ipdom (r,g) = runST (idomST (r, predG g))

-----------------------------------------------------------------------------
-- The rest of the dominator interface, defined as in "Data.Graph.Dom".

-- | /Dominator tree/. Same contract as 'Data.Graph.Dom.domTree'.
domTree :: Rooted -> Tree Node
domTree a@(r,_) =
  let is = filter ((/=r).fst) (idom a)
      tg = fromEdges (fmap swap is)
  in asTree (r,tg)

-- | /Post-dominator tree/. Same contract as 'Data.Graph.Dom.pdomTree'.
pdomTree :: Rooted -> Tree Node
pdomTree a@(r,_) =
  let is = filter ((/=r).fst) (ipdom a)
      tg = fromEdges (fmap swap is)
  in asTree (r,tg)

-- | /Dominators/. Same contract as 'Data.Graph.Dom.dom'.
dom :: Rooted -> [(Node, Path)]
dom = ancestors . domTree

-- | /Post-dominators/. Same contract as 'Data.Graph.Dom.pdom'.
pdom :: Rooted -> [(Node, Path)]
pdom = ancestors . pdomTree

-- | /Post-dominated depth-first search/. Same contract as 'Data.Graph.Dom.pddfs'.
pddfs :: Rooted -> [Node]
pddfs = reverse . rpddfs

-- | /Reverse post-dominated depth-first search/. Same contract as 'Data.Graph.Dom.rpddfs'.
rpddfs :: Rooted -> [Node]
rpddfs = concat . levels . pdomTree

-----------------------------------------------------------------------------

-- | Edges between reachable nodes as preorder numbers: target, source.
data Edges = ENil | ECons {-# UNPACK #-}!Int {-# UNPACK #-}!Int !Edges

-- | Finished nodes, last one first: preorder number and the node itself.
data Fin = FNil | FCons {-# UNPACK #-}!Int {-# UNPACK #-}!Node !Fin

-- | State of the search.
data DFS = DFS
  {-# UNPACK #-}!Int  -- nodes numbered (preorder) so far
  !(IM.IntMap Int)    -- node -> its preorder number
  !Fin                -- the finished nodes
  !Edges              -- the edges seen so far
  {-# UNPACK #-}!Int  -- and how many

-- | One depth-first search from the root: numbers the reachable nodes in
-- preorder (starting at 0), records the order in which they finish, and
-- collects the edges between them. The last node to finish is the root.
dfs :: Rooted -> DFS
dfs (r,g) = visit (DFS 0 IM.empty FNil ENil 0) r
  where
    visit (DFS n num fin es ne) v =
      let !i = n
      in case IS.foldl' (edge i)
                        (DFS (n+1) (IM.insert v i num) fin es ne)
                        (succs v) of
           DFS n2 num2 fin2 es2 ne2 -> DFS n2 num2 (FCons i v fin2) es2 ne2
    edge !i s@(DFS n num fin es ne) w =
      case IM.lookup w num of
        Just j  -> DFS n num fin (ECons j i es) (ne+1)
        Nothing -> case visit s w of
          DFS n2 num2 fin2 es2 ne2 -> DFS n2 num2 fin2 (ECons n i es2) (ne2+1)
    succs v = case IM.lookup v g of
      Just s  -> s
      Nothing -> IS.empty

-----------------------------------------------------------------------------

idomST :: Rooted -> ST s [(Node,Node)]
idomST rg = do
  let DFS n _ fin edges ne = dfs rg

  -- Reverse postorder numbers: rpo[pre] and the node rn[rpo].
  rpo <- newI n
  rn  <- newI n
  let number !_ FNil = return ()
      number !k (FCons p v fs) = do
        wr rpo p k
        wr rn k v
        number (k+1) fs
  number 0 fin

  -- Predecessor lists in reverse postorder numbers: those of node w are
  -- parr[pstart[w] .. pstart[w+1]-1].
  pstart <- newI (n+1)
  parr   <- newI ne
  let zero !i = if i > n then return () else wr pstart i 0 >> zero (i+1)
  zero 0
  let count ENil = return ()
      count (ECons j _ es) = do
        t <- rd rpo j
        c <- rd pstart t
        wr pstart t (c+1)
        count es
  count edges
  let prefix !j = if j > n then return () else do
        a <- rd pstart (j-1)
        b <- rd pstart j
        wr pstart j (a+b)
        prefix (j+1)
  prefix 1
  let place ENil = return ()
      place (ECons j i es) = do
        t <- rd rpo j
        s <- rd rpo i
        o <- rd pstart t
        wr pstart t (o-1)
        wr parr (o-1) s
        place es
  place edges

  -- doms[w] is the current immediate dominator of w, -1 if not yet known.
  doms <- newI n
  let undef !i = if i >= n then return () else wr doms i (-1) >> undef (i+1)
  undef 1
  wr doms 0 0

  let intersect !a !b
        | a == b    = return a
        | a > b     = do a' <- rd doms a; intersect a' b
        | otherwise = do b' <- rd doms b; intersect a b'

      -- Fold the processed predecessors parr[j..hi-1] into the dominator
      -- candidate d (-1: none yet).
      preds !hi !j !d
        | j >= hi   = return d
        | otherwise = do
            p  <- rd parr j
            dp <- rd doms p
            if dp < 0 then preds hi (j+1) d
            else if d < 0 then preds hi (j+1) p
            else do d' <- intersect p d
                    preds hi (j+1) d'

      pass !w !changed
        | w >= n    = return changed
        | otherwise = do
            lo <- rd pstart w
            hi <- rd pstart (w+1)
            d  <- preds hi lo (-1)
            old <- rd doms w
            if d /= old
              then wr doms w d >> pass (w+1) True
              else pass (w+1) changed

      iterate_ = do
        changed <- pass 1 False
        if changed then iterate_ else return ()
  iterate_

  let out !i acc
        | i < 0     = return acc
        | otherwise = do
            v <- rd rn i
            d <- rd doms i
            u <- rd rn d
            out (i-1) ((v,u) : acc)
  out (n-1) []

-----------------------------------------------------------------------------

type Arr s = STUArray s Int Int

newI :: Int -> ST s (Arr s)
newI m = unsafeNewArray_ (0, m-1)
{-# INLINE newI #-}

rd :: Arr s -> Int -> ST s Int
rd = unsafeRead
{-# INLINE rd #-}

wr :: Arr s -> Int -> Int -> ST s ()
wr = unsafeWrite
{-# INLINE wr #-}

-- | The graph with every edge reversed. Every key of the graph stays a key.
predG :: Graph -> Graph
predG g = IM.unionWith IS.union (go g) g0
  where g0 = fmap (const IS.empty) g
        go = IM.foldrWithKey (\i a m ->
                IS.foldl' (\m' p -> IM.insertWith IS.union p
                                                  (IS.singleton i) m')
                          m a)
             IM.empty
