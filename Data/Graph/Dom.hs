{-# LANGUAGE CPP #-}
{-# LANGUAGE RankNTypes, BangPatterns, FlexibleContexts #-}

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

-----------------------------------------------------------------------------

type Node       = Int
type Path       = [Node]
type Edge       = (Node,Node)
type Graph      = IntMap IntSet
type Rooted     = (Node, Graph)

-----------------------------------------------------------------------------

-- | /Dominators/.
-- Complexity as for @idom@
dom :: Rooted -> [(Node, Path)]
dom = ancestors . domTree

-- | /Post-dominators/.
-- Complexity as for @idom@.
pdom :: Rooted -> [(Node, Path)]
pdom = ancestors . pdomTree

-- | /Dominator tree/.
-- Complexity as for @idom@.
domTree :: Rooted -> Tree Node
domTree a@(r,_) =
  let is = filter ((/=r).fst) (idom a)
      tg = fromEdges (fmap swap is)
  in asTree (r,tg)

-- | /Post-dominator tree/.
-- Complexity as for @idom@.
pdomTree :: Rooted -> Tree Node
pdomTree a@(r,_) =
  let is = filter ((/=r).fst) (ipdom a)
      tg = fromEdges (fmap swap is)
  in asTree (r,tg)

-- | /Immediate dominators/.
-- /O(|E|*alpha(|E|,|V|))/, where /alpha(m,n)/ is
-- \"a functional inverse of Ackermann's function\".
--
-- This Complexity bound assumes /O(1)/ indexing. Since we're
-- using @IntMap@, it has an additional /lg |V|/ factor
-- somewhere in there. I'm not sure where.
--
-- The result has a pair @(node, immediate dominator)@ for every node the
-- root reaches, and @(root, root)@ for the root. The order of the pairs is
-- not specified. A successor without a key in the map is a node without
-- successors.
idom :: Rooted -> [(Node,Node)]
idom rg = runST (evalS idomM =<< initEnv rg)

-- | /Immediate post-dominators/.
-- Complexity as for @idom@.
ipdom :: Rooted -> [(Node,Node)]
ipdom rg = runST (evalS idomM =<< initEnv (second predG rg))

-----------------------------------------------------------------------------

-- | /Post-dominated depth-first search/.
pddfs :: Rooted -> [Node]
pddfs = reverse . rpddfs

-- | /Reverse post-dominated depth-first search/.
rpddfs :: Rooted -> [Node]
rpddfs = concat . levels . pdomTree

-----------------------------------------------------------------------------

type Dom s a = S s (Env s) a
type NodeMap a  = IntMap a
-- Inside the algorithm a node is its depth-first number (1 is the root,
-- 0 is "no node"). 'rnE' maps these numbers back to the caller's nodes.
data Env s = Env
  {bucketE    :: !Graph
  ,dfsE       :: {-# UNPACK #-}!Int -- ^ number of reachable nodes
  ,zeroE      :: {-# UNPACK #-}!Node
  ,labelE     :: {-# UNPACK #-}!(Arr s Node)
  ,parentE    :: {-# UNPACK #-}!(Arr s Node)
  ,ancestorE  :: {-# UNPACK #-}!(Arr s Node)
  ,childE     :: {-# UNPACK #-}!(Arr s Node)
  ,sdnoE      :: {-# UNPACK #-}!(Arr s Int)
  ,sizeE      :: {-# UNPACK #-}!(Arr s Int)
  ,domE       :: {-# UNPACK #-}!(Arr s Node)
  -- | Predecessors: those of node w are
  -- @predArrE[predStartE[w] .. predStartE[w+1]-1]@.
  ,predStartE :: {-# UNPACK #-}!(Arr s Int)
  ,predArrE   :: {-# UNPACK #-}!(Arr s Node)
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
    z <- sdnoM w
    pw <- parentM w
    link pw w
    -- Add w to the bucket of z, then take the bucket of pw and clear it,
    -- so later children of pw do not process its entries again. When z is
    -- pw, the immediate dominator of w is pw: it is stored directly, w
    -- enters no bucket, and the map is only touched if the bucket of pw
    -- was not empty.
    when (z == pw) (store domE w pw)
    bps <- state (\e ->
      let b0 = bucketE e
          clear b = e{bucketE=IM.insert pw IS.empty b}
      in if z == pw
        then let taken = b0 ! pw
             in if IS.null taken then ([], e)
                                 else (IS.toList taken, clear b0)
        else let b1 = IM.adjust (w`IS.insert`) z b0
                 taken = b1 ! pw
             in if IS.null taken then ([], e{bucketE=b1})
                                 else (IS.toList taken, clear b1))
    forM_ bps (\v-> do
      u <- eval v
      su <- sdnoM u
      sv <- sdnoM v
      let dv = case su < sv of
                True-> u
                False-> pw
      store domE v dv))
  forM_ [2..n] (\w-> do
    z <- sdnoM w
    dw <- domM w
    when (dw /= z)
      (do ddw <- domM dw
          store domE w ddw))
  fromEnv

-----------------------------------------------------------------------------

eval :: Node -> Dom s Node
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

compress :: Node -> Dom s ()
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

link :: Node -> Node -> Dom s ()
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

-- | Edges between reachable nodes as depth-first numbers: target, source.
data Edges = ENil | ECons {-# UNPACK #-}!Int {-# UNPACK #-}!Int !Edges

-- | State of the numbering search.
data DFS = DFS
  {-# UNPACK #-}!Int  -- nodes numbered so far
  !(NodeMap Int)      -- node -> its number
  ![Node]             -- the numbered nodes, last one first
  ![Int]              -- their parents' numbers, same order
  !Edges              -- the edges seen so far
  {-# UNPACK #-}!Int  -- and how many

-- | Number the nodes reachable from the root in depth-first preorder,
-- starting at 1. Nodes the root does not reach get no number, so the graph
-- needs no pruning and no renaming beforehand.
dfsNum :: Rooted -> DFS
dfsNum (r,g) = visit (DFS 0 mempty [] [] ENil 0) 0 r
  where
    visit (DFS n num vs ps es ne) p v =
      let !i = n+1
      in IS.foldl' (edge i)
                   (DFS i (IM.insert v i num) (v:vs) (p:ps) es ne)
                   (g ! v)
    edge !i s@(DFS n num vs ps es ne) w =
      case IM.lookup w num of
        Just j  -> DFS n num vs ps (ECons j i es) (ne+1)
        Nothing -> case visit s i w of
          DFS n2 num2 vs2 ps2 es2 ne2 ->
            DFS n2 num2 vs2 ps2 (ECons (n+1) i es2) (ne2+1)

-----------------------------------------------------------------------------

initEnv :: Rooted -> ST s (Env s)
initEnv rg = do
  let DFS n _ nodes parents0 edges ne = dfsNum rg
      ns        = [0..n]
      m         = n+1

  let bucket = IM.fromList
        (zip ns (repeat mempty))

  rna       <- newI m
  parent    <- newI m
  let fill !i (v:vs) (p:ps) = (rna.=v) i >> (parent.=p) i >> fill (i-1) vs ps
      fill _ _ _ = return ()
  fill n nodes parents0

  doms      <- newI m
  sdno      <- newI m
  size      <- newI m
  ancestor  <- newI m
  child     <- newI m
  label     <- newI m

  -- Initialize all arrays
  forM_ [0..n] (doms.=0)
  forM_ [0..n] (\i-> (sdno.=i) i)
  forM_ [0..n] (\i-> (label.=i) i)
  forM_ [1..n] (size.=1)
  forM_ [0..n] (ancestor.=0)
  forM_ [0..n] (child.=0)

  (doms.=1) 1
  (size.=0) 0

  -- Predecessor lists. Count the edges into each node, turn the counts
  -- into end offsets, then fill backwards so that every offset ends up at
  -- the start of its node's list.
  pstart    <- newI (m+1)
  parr      <- newI ne
  forM_ [0..n+1] (pstart.=0)
  let count ENil = return ()
      count (ECons j _ es) = do
        c <- pstart!:j
        (pstart.=(c+1)) j
        count es
  count edges
  forM_ [1..n] (\j-> do
    a <- pstart!:(j-1)
    b <- pstart!:j
    (pstart.=(a+b)) j)
  (pstart.=ne) (n+1)
  let place ENil = return ()
      place (ECons j i es) = do
        o <- pstart!:j
        (pstart.=(o-1)) j
        (parr.=i) (o-1)
        place es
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
    ,bucketE    = bucket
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

zeroM :: Dom s Node
zeroM = gets zeroE
domM :: Node -> Dom s Node
domM = fetch domE
-- | Run the action on every predecessor of the node.
forPreds :: Node -> (Node -> Dom s ()) -> Dom s ()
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
sizeM :: Node -> Dom s Int
sizeM = fetch sizeE
sdnoM :: Node -> Dom s Int
sdnoM = fetch sdnoE
childM :: Node -> Dom s Node
childM = fetch childE
ancestorM :: Node -> Dom s Node
ancestorM = fetch ancestorE
parentM :: Node -> Dom s Node
parentM = fetch parentE
labelM :: Node -> Dom s Node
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

-- predG :: Graph -> Graph
-- predG g = IM.unionWith IS.union (go g) g0
--   where g0 = fmap (const mempty) g
--         f :: IntMap IntSet -> Int -> IntSet -> IntMap IntSet
--         f m i a = foldl' (\m p -> IM.insertWith mappend p
--                                       (IS.singleton i) m)
--                         m
--                        (IS.toList a)
--         go :: IntMap IntSet -> IntMap IntSet
--         go = flip IM.foldlWithKey' mempty f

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

-- collect :: (Ord b) => (c -> c -> c)
--         -> (a -> b) -> (a -> c) -> [a] -> Map b c
-- collect (<>) f g
--   = foldl' (\m a -> SM.insertWith (<>)
--                                   (f a)
--                                   (g a) m) mempty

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

-- The methods are written out and marked INLINE: with @(<*>) = ap@ and the
-- default @(>>)@ the one-shot lambdas made things slower, because '<*>'
-- was then called as a function once per node.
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

-- Redefine Data.Bifunctor.second for GHC 7 compatibility
second :: (b -> c) -> (a, b) -> (a, c)
second f (a, b) = (a, f b)
