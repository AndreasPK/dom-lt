{-# LANGUAGE CPP #-}
{-# LANGUAGE RankNTypes, BangPatterns, FlexibleContexts, NamedFieldPuns #-}

#if __GLASGOW_HASKELL__ >= 800
{-# LANGUAGE Strict #-}
#endif

{- |
  Module      :  Data.Graph.Dom
  Copyright   :  (c) Matt Morrow 2009
  License     :  BSD3
  Maintainer  :  <klebinger.andreas@gmx.at>
  Stability   :  stable
  Portability :  portable

  The Lengauer-Tarjan graph dominators algorithm.

    \[1\] Lengauer, Tarjan,
      /A Fast Algorithm for Finding Dominators in a Flowgraph/, 1979.

    \[2\] Muchnick,
      /Advanced Compiler Design and Implementation/, 1997.

    \[3\] Brisk, Sarrafzadeh,
      /Interference Graphs for Procedures in Static Single/
      /Information Form are Interval Graphs/, 2007.

 * Strictness

 Unless stated otherwise all exposed functions might fully evaluate their input
 but are not guaranteed to do so.

-}

module Data.Graph.Dom (
   Node,Path,Edge
  ,Graph,Rooted
  ,idom,ipdom
  ,domTree,pdomTree
  ,dom,pdom
  ,pddfs,rpddfs
  ,fromAdj,fromEdges
  ,toAdj,toEdges
  ,asTree,asGraph
  ,parents,ancestors
) where

import Data.Monoid(Monoid(..))
import Data.Tuple (swap)

import Data.Tree
import Data.List
import Data.IntMap(IntMap)
import Data.IntSet(IntSet)
import qualified Data.IntSet as IS

import Control.Applicative
import Control.Monad

#if MIN_VERSION_containers(0, 5, 0)
import qualified Data.IntMap.Strict as IM
import Control.Monad.ST.Strict
#else
import qualified Data.IntMap as IM
import Control.Monad.ST
#endif

import Data.Array.ST
import Data.Array.Base
  (unsafeNewArray_
  ,unsafeWrite,unsafeRead)

import GHC.Exts (oneShot)

import Data.Graph.Dom.Shared
  ( Node, DNode, Path, Edge, Graph, Rooted
  , fromAdj, fromEdges, toAdj, toEdges, asTree, asGraph, parents, ancestors
  , predG, second
  , Edges(..), DFS(..), dfsNum
  , domTreeOf, domOf, rpddfsOf, pddfsOf
  )

-----------------------------------------------------------------------------

-- | /Dominators/.
-- Complexity as for @idom@
dom :: Rooted -> [(Node, Path)]
dom = domOf idom

-- | /Post-dominators/.
-- Complexity as for @idom@.
pdom :: Rooted -> [(Node, Path)]
pdom = domOf ipdom

-- | /Dominator tree/.
-- Complexity as for @idom@.
domTree :: Rooted -> Tree Node
domTree = domTreeOf idom

-- | /Post-dominator tree/.
-- Complexity as for @idom@.
pdomTree :: Rooted -> Tree Node
pdomTree = domTreeOf ipdom

-- | /Immediate dominators/.
-- /O(|E|*alpha(|E|,|V|))/, where /alpha(m,n)/ is
-- \"a functional inverse of Ackermann's function\".
--
-- This Complexity bound assumes /O(1)/ indexing. Since we're
-- using @IntMap@, it has an additional /lg |V|/ factor
-- somewhere in there. I'm not sure where.
idom :: Rooted -> [(Node,Node)]
idom rg = runST (evalS idomM =<< initEnv rg)

-- | /Immediate post-dominators/.
-- Complexity as for @idom@.
ipdom :: Rooted -> [(Node,Node)]
ipdom rg = runST (evalS idomM =<< initEnv (second predG rg))

-----------------------------------------------------------------------------

-- | /Post-dominated depth-first search/.
pddfs :: Rooted -> [Node]
pddfs = pddfsOf ipdom

-- | /Reverse post-dominated depth-first search/.
rpddfs :: Rooted -> [Node]
rpddfs = rpddfsOf ipdom

-----------------------------------------------------------------------------

type Dom s a = S s (Env s) a
-- Inside the main algorithm (idomM) a node is its depth-first number
-- with 1 being the root and 0 as "no node".
-- 'rnE' maps these numbers back to the caller's nodes.
data Env s = Env
  -- Buckets as a cursor variant. (Plain comment: a `-- |` here breaks GHC 8.10 -haddock.)
  --   head[z] = v_0 /= 0  =>  v_0 is the first node in bucket z
  --   head[z] = 0         =>  bucket z is empty
  --   next[v_i] = v_j /= 0 =>  v_j is the node after v_i in v_i's bucket
  --   next[v_i] = 0        =>  v_i is the last node of its bucket; the walk ends
  -- A node is in at most one bucket at a time, so one next-slot per node suffices.
  {bucketHeadE :: {-# UNPACK #-}!(Arr s DNode)
  ,bucketNextE :: {-# UNPACK #-}!(Arr s DNode)
  ,dfsE       :: {-# UNPACK #-}!Int -- ^ number of reachable nodes
  ,zeroE      :: {-# UNPACK #-}!DNode
  ,labelE     :: {-# UNPACK #-}!(Arr s DNode)
  ,parentE    :: {-# UNPACK #-}!(Arr s DNode)
  ,ancestorE  :: {-# UNPACK #-}!(Arr s DNode)
  ,childE     :: {-# UNPACK #-}!(Arr s DNode)
  ,sdnoE      :: {-# UNPACK #-}!(Arr s DNode)
  ,sizeE      :: {-# UNPACK #-}!(Arr s Int)
  ,domE       :: {-# UNPACK #-}!(Arr s DNode)
  -- | Predecessors CSR encoded: those of node w are
  -- @predArrE[predStartE[w] .. predStartE[w+1]-1]@.
  ,predStartE :: {-# UNPACK #-}!(Arr s Int)
  ,predArrE   :: {-# UNPACK #-}!(Arr s DNode)
  ,rnE        :: {-# UNPACK #-}!(Arr s Node)}

-----------------------------------------------------------------------------

idomM :: Dom s [(Node,Node)]
idomM = do
  n <- gets dfsE
  forM_ [n,n-1..2] (\w-> do
    forPreds w (\v-> do
      sw <- sdnoM w
      u <- eval v
      su <- sdnoM u
      when (su < sw)
        (store sdnoE w su))
    sdom_w <- sdnoM w
    pw <- parentM w
    link pw w
    -- If sdom w = parent w then idom = sdom (theorem 2) and we store that
    -- right away skipping the bucket.
    if sdom_w == pw
      then store domE w pw
      -- add w to bucket[sdom_w]
      else do
        h <- fetch bucketHeadE sdom_w
        store bucketNextE w h
        store bucketHeadE sdom_w w
    -- take the bucket of pw and clear it
    v0 <- fetch bucketHeadE pw
    when (v0 /= 0) (store bucketHeadE pw 0)
    let drain v = when (v /= 0) (do
          u <- eval v
          su <- sdnoM u
          sv <- sdnoM v
          let dv = case su < sv of
                    True-> u
                    False-> pw
          store domE v dv
          drain =<< fetch bucketNextE v)
    drain v0
    )

  forM_ [2..n] (\w-> do
    sdom_w <- sdnoM w
    dw <- domM w
    when (dw /= sdom_w)
      (do ddw <- domM dw
          store domE w ddw))
  fromEnv

-----------------------------------------------------------------------------

eval :: DNode -> Dom s DNode
eval v = do
  n0 <- zeroM
  a  <- ancestorM v
  case a==n0 of
    True-> labelM v
    False-> do
      compress v
      a   <- ancestorM v
      l   <- labelM v
      la  <- labelM a
      sl  <- sdnoM l
      sla <- sdnoM la
      case sl <= sla of
        True-> return l
        False-> return la

compress :: DNode -> Dom s ()
compress v = do
  n0  <- zeroM
  a   <- ancestorM v
  aa  <- ancestorM a
  when (aa /= n0) (do
    compress a
    a   <- ancestorM v
    aa  <- ancestorM a
    l   <- labelM v
    la  <- labelM a
    sl  <- sdnoM l
    sla <- sdnoM la
    when (sla < sl)
      (store labelE v la)
    store ancestorE v aa)

-----------------------------------------------------------------------------

link :: DNode -> DNode -> Dom s ()
link v w = do
  n0  <- zeroM
  lw  <- labelM w
  slw <- sdnoM lw
  let balance s = do
        c   <- childM s
        lc  <- labelM c
        slc <- sdnoM lc
        case slw < slc of
          False-> return s
          True-> do
            zs  <- sizeM s
            zc  <- sizeM c
            cc  <- childM c
            zcc <- sizeM cc
            case 2*zc <= zs+zcc of
              True-> do
                store ancestorE c s
                store childE s cc
                balance s
              False-> do
                store sizeE c zs
                store ancestorE s c
                balance c
  s   <- balance w
  lw  <- labelM w
  zw  <- sizeM w
  store labelE s lw
  store sizeE v . (+zw) =<< sizeM v
  let follow s = do
        when (s /= n0) (do
          store ancestorE s v
          follow =<< childM s)
  zv  <- sizeM v
  follow =<< case zv < 2*zw of
              False-> return s
              True-> do
                cv <- childM v
                store childE v s
                return cv

-----------------------------------------------------------------------------

initEnv :: Rooted -> ST s (Env s)
initEnv rg = do
  --  and edges
  let DFS{ dfs_n        = n
         , dfs_numbered = nodes
         , dfs_parents  = parents0
         , dfs_edges    = edges
         , dfs_edge_count     = ne } = dfsNum rg
      ns        = [0..n]
      m         = n+1

  rna       <- newI m
  parent    <- newI m
  -- Map DNode->Node and DNode->Parent
  let fill !i (v:vs) (p:ps) = (rna.=v) i >> (parent.=p) i >> fill (i-1) vs ps
      fill _ _ _ = return ()
  fill n nodes parents0

  doms      <- newI m
  sdno      <- newI m
  size      <- newI m
  ancestor  <- newI m
  child     <- newI m
  label     <- newI m

  bhead     <- newI m
  bnext     <- newI m
  pstart    <- newI (m+1)

  -- Initialize all arrays in one pass
  forM_ [0..n] (\i-> do
    (doms.=0) i
    (sdno.=i) i
    (label.=i) i
    (size.=1) i
    (ancestor.=0) i
    (child.=0) i
    (bhead.=0) i
    (bnext.=0) i
    (pstart.=0) i)
  (pstart.=0) (n+1)

  (doms.=1) 1
  (size.=0) 0

  -- Edges as CSR array: after the passes below,
  --   pstart[target] = parr_start_offset
  --   parr[pstart[target]+i] = ith edge source into target, i=0 for first edge.
  parr      <- newI ne
  let count ENil = return ()
      count ECons{ e_target, e_es } = do
        c <- pstart!:e_target
        (pstart.=(c+1)) e_target
        count e_es
  count edges
  forM_ [1..n] (\j-> do
    a <- pstart!:(j-1)
    b <- pstart!:j
    (pstart.=(a+b)) j)
  (pstart.=ne) (n+1)
  let place ENil = return ()
      place ECons{ e_target, e_src, e_es } = do
        o <- pstart!:e_target
        (pstart.=(o-1)) e_target
        (parr.=e_src) (o-1)
        place e_es
  place edges

  return (Env
    {rnE        = rna
    ,dfsE       = n
    ,zeroE      = 0
    ,labelE     = label
    ,parentE    = parent
    ,ancestorE  = ancestor
    ,childE     = child
    ,sdnoE      = sdno
    ,sizeE      = size
    ,predStartE = pstart
    ,predArrE   = parr
    ,bucketHeadE = bhead
    ,bucketNextE = bnext
    ,domE       = doms})

fromEnv :: Dom s [(Node,Node)]
fromEnv = do
  dom   <- gets domE
  rn    <- gets rnE
  n     <- gets dfsE
  forM [1..n] (\i-> do
    j <- st(rn!:i)
    d <- st(dom!:i)
    k <- st(rn!:d)
    return (j,k))

-----------------------------------------------------------------------------

zeroM :: Dom s DNode
zeroM = gets zeroE
domM :: DNode -> Dom s DNode
domM = fetch domE
-- | Run the action on every predecessor of the node.
forPreds :: DNode -> (DNode -> Dom s ()) -> Dom s ()
forPreds w f = do
  ps <- gets predStartE
  pa <- gets predArrE
  lo <- st (ps!:w)
  hi <- st (ps!:(w+1))
  let go j = when (j < hi) (do
        v <- st (pa!:j)
        f v
        go (j+1))
  go lo
sizeM :: DNode -> Dom s Int
sizeM = fetch sizeE
sdnoM :: DNode -> Dom s DNode
sdnoM = fetch sdnoE
childM :: DNode -> Dom s DNode
childM = fetch childE
ancestorM :: DNode -> Dom s DNode
ancestorM = fetch ancestorE
parentM :: DNode -> Dom s DNode
parentM = fetch parentE
labelM :: DNode -> Dom s DNode
labelM = fetch labelE
-----------------------------------------------------------------------------

type A = STUArray
type Arr s a = A s Int a

infixl 9 !:
infixr 2 .=

-- | arr .= x idx => write x to index
(.=) :: (MArray (A s) a (ST s))
     => Arr s a -> a -> Int -> ST s ()
(v .= x) i = unsafeWrite v i x

(!:) :: (MArray (A s) a (ST s))
     => A s Int a -> Int -> ST s a
a !: i = do
  o <- unsafeRead a i
  return $! o

new :: (MArray (A s) a (ST s))
    => Int -> ST s (Arr s a)
new n = unsafeNewArray_ (0,n-1)

newI :: Int -> ST s (Arr s Int)
newI = new

-- newD :: Int -> ST s (Arr s Double)
-- newD = new

-- dump :: (MArray (A s) a (ST s)) => Arr s a -> ST s [a]
-- dump a = do
--   (m,n) <- getBounds a
--   forM [m..n] (\i -> a!:i)

-- arr :: (MArray (A s) a (ST s)) => [a] -> ST s (Arr s a)
-- arr xs = do
--   let n = length xs
--   a <- new n
--   go a n 0 xs
--   return a
--   where go _ _ _    [] = return ()
--         go a n i (x:xs)
--           | i <= n = (a.=x) i >> go a n (i+1) xs
--           | otherwise = return ()

-----------------------------------------------------------------------------

-- Nothing better than reinvinting the state monad.
newtype S z s a = S {unS :: forall o. (a -> s -> ST z o) -> s -> ST z o}

-- | The one-shot trick of GHC's own state monads (Note [The one-shot state
-- monad trick] in GHC.Utils.Monad): every action is built with 'mkS', which
-- marks the continuation and state lambdas as one-shot, so that a function
-- returning an action is eta-expanded over them.
mkS :: (forall o. (a -> s -> ST z o) -> s -> ST z o) -> S z s a
mkS m = S (oneShot (\k -> oneShot (\s -> m k s)))
{-# INLINE mkS #-}

instance Functor (S z s) where
  fmap f (S g) = mkS (\k -> g (k . f))
instance Monad (S z s) where
  return = pure
  S g >>= f = mkS (\k -> g (\a -> unS (f a) k))
  {-# INLINE (>>=) #-}
  (>>) = (*>)
  {-# INLINE (>>) #-}
instance Applicative (S z s) where
  pure a = mkS (\k -> k a)
  {-# INLINE pure #-}
  S f <*> S g = mkS (\k -> f (\h -> g (\a -> k (h a))))
  {-# INLINE (<*>) #-}
  S g *> S h = mkS (\k -> g (\_ -> h k))
  {-# INLINE (*>) #-}
-- get :: S z s s
-- get = S (\k s -> k s s)
gets :: (s -> a) -> S z s a
gets f = mkS (\k s -> k (f s) s)
-- set :: s -> S z s ()
-- set s = S (\k _ -> k () s)
state :: (s -> (a, s)) -> S z s a
state f = mkS (\k s -> case f s of (a, s') -> k a s')
-- runS :: S z s a -> s -> ST z (a, s)
-- runS (S g) = g (\a s -> return (a,s))
evalS :: S z s a -> s -> ST z a
evalS (S g) = g ((return .) . const)
-- execS :: S z s a -> s -> ST z s
-- execS (S g) = g ((return .) . flip const)
st :: ST z a -> S z s a
st m = mkS (\k s-> do
  a <- m
  k a s)
store :: (MArray (A z) a (ST z))
      => (s -> Arr z a) -> Int -> a -> S z s ()
store f i x = do
  a <- gets f
  st ((a.=x) i)
fetch :: (MArray (A z) a (ST z))
      => (s -> Arr z a) -> Int -> S z s a
fetch f i = do
  a <- gets f
  st (a!:i)
