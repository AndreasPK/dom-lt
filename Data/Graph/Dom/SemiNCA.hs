{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}

{- |
  Module      :  Data.Graph.Dom.SemiNCA
  License     :  BSD3

  Disclaimer: The implementation is LLM derived based on the paper:

  The SEMI-NCA dominator algorithm.

    \[1\] Georgiadis, Tarjan, Werneck,
      /Finding Dominators in Practice/, 2006.

-}
module Data.Graph.Dom.SemiNCA (idom, ipdom, domTree, pdomTree, dom, pdom, pddfs, rpddfs) where

import Data.Graph.Dom (Rooted, Node, Path, Graph, asTree, fromEdges, ancestors)
import Data.Tree (Tree, levels)
import Data.Tuple (swap)

import qualified Data.List as L
import Data.IntMap (IntMap)
import qualified Data.IntSet as IS

#if MIN_VERSION_containers(0, 5, 0)
import qualified Data.IntMap.Strict as IM
import Control.Monad.ST.Strict
#else
import qualified Data.IntMap as IM
import Control.Monad.ST
#endif

import Data.Array.ST (STUArray)
import Data.Array.Base (unsafeNewArray_, unsafeWrite, unsafeRead)

-----------------------------------------------------------------------------

-- | Immediate dominators, same contract as 'Data.Graph.Dom.idom'.
idom :: Rooted -> [(Node,Node)]
idom rg = runST (snca rg)

-- | Immediate post-dominators, same contract as 'Data.Graph.Dom.ipdom'.
ipdom :: Rooted -> [(Node,Node)]
ipdom (r,g) = runST (snca (r, predG g))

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

type Arr s = STUArray s Int Int

rd :: Arr s -> Int -> ST s Int
rd = unsafeRead
{-# INLINE rd #-}

wr :: Arr s -> Int -> Int -> ST s ()
wr = unsafeWrite
{-# INLINE wr #-}

newA :: Int -> ST s (Arr s)
newA n = unsafeNewArray_ (0, n-1)
{-# INLINE newA #-}

-- Inside the algorithm a node is its depth-first number (1 is the root,
-- 0 is "no node"); 'rn' maps the numbers back to the caller's nodes.
snca :: Rooted -> ST s [(Node,Node)]
snca rg = do
  let DFS n _ nodes parents0 edges ne = dfsNum rg
      m = n+1

  -- rn: number -> node.  anc: ancestor in the linked forest, starts as
  -- the parent.  dom: the immediate dominator, starts as the parent.
  -- label: smallest semidominator number on the compressed path.
  -- semi: the semidominator number.
  rn    <- newA m
  anc   <- newA m
  dom   <- newA m
  label <- newA m
  semi  <- newA m
  let fill !i (v:vs) (p:ps) = do
        wr rn i v
        wr anc i p
        wr dom i p
        wr label i i
        fill (i-1) vs ps
      fill _ _ _ = return ()
  fill n nodes parents0

  -- Predecessors in CSR form: those of w are parr[pstart[w] .. pstart[w+1]-1].
  pstart <- newA (m+1)
  parr   <- newA ne
  let zero !i = if i > m then return () else wr pstart i 0 >> zero (i+1)
  zero 0
  let count ENil = return ()
      count (ECons j _ es) = do
        c <- rd pstart j
        wr pstart j (c+1)
        count es
  count edges
  let prefix !j !acc
        | j > n = wr pstart (n+1) ne
        | otherwise = do
            c <- rd pstart j
            let !acc' = acc + c
            wr pstart j acc'
            prefix (j+1) acc'
  prefix 1 0
  let place ENil = return ()
      place (ECons j i es) = do
        o <- rd pstart j
        let !o' = o-1
        wr pstart j o'
        wr parr o' i
        place es
  place edges

  -- Semidominators in reverse preorder. While w is processed exactly the
  -- nodes numbered above w are linked, each to its parent, so a node v is
  -- linked iff v > w and the root of its tree is the first ancestor <= w.
  let -- Make anc[v] the root of v's tree and label[v] the minimum label
      -- on the path from v up to, but excluding, that root. v is linked.
      compress !w !v = do
        a <- rd anc v
        if a <= w then return () else do
          compress w a
          la <- rd label a
          lv <- rd label v
          if la < lv then wr label v la else return ()
          aa <- rd anc a
          wr anc v aa
      -- The smallest semidominator number on the path to v's tree root.
      eval !w !v
        | v <= w    = return v
        | otherwise = compress w v >> rd label v
      semiLoop !w
        | w < 2 = return ()
        | otherwise = do
            lo <- rd pstart w
            hi <- rd pstart (w+1)
            let preds !j !s
                  | j >= hi = return s
                  | otherwise = do
                      v <- rd parr j
                      u <- eval w v
                      preds (j+1) (if u < s then u else s)
            s <- preds lo w
            wr semi w s
            wr label w s
            semiLoop (w-1)
  semiLoop n

  -- Immediate dominators in preorder: the idom of w is the nearest
  -- ancestor of parent(w) in the dominator tree numbered <= semi(w).
  let climb !s !d
        | d <= s = return d
        | otherwise = rd dom d >>= climb s
      idomLoop !w
        | w > n = return ()
        | otherwise = do
            s <- rd semi w
            p <- rd dom w
            d <- climb s p
            wr dom w d
            idomLoop (w+1)
  idomLoop 2
  if n >= 1 then wr dom 1 1 else return ()

  let out !i acc
        | i < 1 = return acc
        | otherwise = do
            j <- rd rn i
            d <- rd dom i
            k <- rd rn d
            out (i-1) ((j,k):acc)
  out n []

-----------------------------------------------------------------------------

-- | Edges between reachable nodes as depth-first numbers: target, source.
data Edges = ENil | ECons {-# UNPACK #-}!Int {-# UNPACK #-}!Int !Edges

-- | State of the numbering search.
data DFS = DFS
  {-# UNPACK #-}!Int  -- nodes numbered so far
  !(IntMap Int)       -- node -> its number
  ![Node]             -- the numbered nodes, last one first
  ![Int]              -- their parents' numbers, same order
  !Edges              -- the edges seen so far
  {-# UNPACK #-}!Int  -- and how many

-- | Number the nodes reachable from the root in depth-first preorder,
-- starting at 1. Nodes the root does not reach get no number.
dfsNum :: Rooted -> DFS
dfsNum (r,g) = visit (DFS 0 IM.empty [] [] ENil 0) 0 r
  where
    visit (DFS n num vs ps es ne) p v =
      let !i = n+1
      in IS.foldl' (edge i)
                   (DFS i (IM.insert v i num) (v:vs) (p:ps) es ne)
                   (IM.findWithDefault IS.empty v g)
    edge !i s@(DFS n num vs ps es ne) w =
      case IM.lookup w num of
        Just j  -> DFS n num vs ps (ECons j i es) (ne+1)
        Nothing -> case visit s i w of
          DFS n2 num2 vs2 ps2 es2 ne2 ->
            DFS n2 num2 vs2 ps2 (ECons (n+1) i es2) (ne2+1)

-----------------------------------------------------------------------------

predG :: Graph -> Graph
predG g = IM.unionWith IS.union (go g) g0
  where g0 = fmap (const IS.empty) g
        go = IM.foldrWithKey (\i a m ->
                L.foldl' (\m' p -> IM.insertWith IS.union p
                                      (IS.singleton i) m')
                        m
                       (IS.toList a)) IM.empty
