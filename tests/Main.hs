{-# LANGUAGE CPP #-}

#if __GLASGOW_HASKELL__ >= 800
{-# OPTIONS_GHC -Wno-missing-signatures #-}
#endif

module Main (main) where

import Data.Graph.Dom as G
import Data.Tree
import System.Exit

import Control.Monad (forM_)
import Data.Bits (shiftR, (.&.))
import qualified Data.IntMap as IM
import qualified Data.IntSet as IS
import Data.List (sort)

import Test.HUnit hiding (Node,Path)

g0 :: Graph
g0 = fromAdj
  [(1,[2,3])
  ,(2,[3])
  ,(3,[4])
  ,(4,[3,5,6])
  ,(5,[7])
  ,(6,[7])
  ,(7,[4,8])
  ,(8,[3,9,10])
  ,(9,[1])
  ,(10,[7])]

g1 :: Graph
g1 = fromAdj
  [(0,[1])
  ,(1,[2,3])
  ,(2,[7])
  ,(3,[4])
  ,(4,[5,6])
  ,(5,[7])
  ,(6,[4])
  ,(7,[])]

main = do
  result_counts <- runTestTT tests
  putStrLn $ showCounts result_counts
  if (errors result_counts + failures result_counts) > 0
    then exitWith $ ExitFailure 1
    else exitWith   ExitSuccess

tests :: Test
tests =
  TestList $
    map TestCase
      [dom0, dom1, pdom0, pdom1, ipdom0, ipdom1, dom_t_g0, dom_t_g1, dom_pt_g0, dom_pt_g1,
       dom_T2_g3, generated, idom_keyless, idom_unreachable, idom_root_only]

g0_rooted, g1_rooted :: Rooted
g0_rooted = (1,g0)
g1_rooted = (0,g1)

dom0 = assertEqual "dom g0"
        [(2,[1]),(3,[1]),(4,[3,1]),(5,[4,3,1]),(6,[4,3,1]),(7,[4,3,1]),(8,[7,4,3,1]),(9,[8,7,4,3,1]),(10,[8,7,4,3,1])]
        (dom g0_rooted)

dom1 = assertEqual "dom g1"
        [(1,[0]),(2,[1,0]),(3,[1,0]),(7,[1,0]),(4,[3,1,0]),(5,[4,3,1,0]),(6,[4,3,1,0])]
        (dom g1_rooted)

pdom0 = assertEqual "pdom g0"
        [(9,[1]),(8,[9,1]),(7,[8,9,1]),(4,[7,8,9,1]),(5,[7,8,9,1]),(6,[7,8,9,1]),(10,[7,8,9,1]),(3,[4,7,8,9,1]),(2,[3,4,7,8,9,1])]
        (pdom g0_rooted)

pdom1 = assertEqual "pdom g1"
        []
        (pdom g1_rooted)

-- The order of the pairs is not part of the interface.
ipdom0 = assertEqual "ipdom g0"
          (sort [(10,7),(8,9),(9,1),(7,8),(6,7),(5,7),(4,7),(3,4),(2,3),(1,1)])
          (sort (ipdom g0_rooted))

ipdom1 = assertEqual "ipdom g1"
          [(0,0)]
          (ipdom g1_rooted)

dom_t_g0 = assertEqual "domTree g0"
            (  Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []},Node {rootLabel = 3, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []},Node {rootLabel = 7, subForest = [Node {rootLabel = 8, subForest = [Node {rootLabel = 9, subForest = []},Node {rootLabel = 10, subForest = []}]}]}]}]}]}  )
            (domTree g0_rooted)

dom_t_g1 = assertEqual "domTree g1"
            (  Node {rootLabel = 0, subForest = [Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []},Node {rootLabel = 3, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []}]}]}, Node {rootLabel = 7, subForest = []}]}]}  )
            (domTree g1_rooted)

dom_pt_g0 = assertEqual "pdomTree g0"
              (  Node {rootLabel = 1, subForest = [Node {rootLabel = 9, subForest = [Node {rootLabel = 8, subForest = [Node {rootLabel = 7, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 3, subForest = [Node {rootLabel = 2, subForest = []}]}]},Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []},Node {rootLabel = 10, subForest = []}]}]}]}]}  )
              (pdomTree g0_rooted)

dom_pt_g1 = assertEqual "pdomTree g1"
              (  Node {rootLabel = 0, subForest = []}  )
              (pdomTree g1_rooted)

g3_edges :: Graph
g3_edges = fromAdj [(0,[3,6]), (3,[8,9]), (6,[99]), (8,[11]), (9,[16]), (11,[99]), (12,[99]), (13,[99]), (16,[12,13]), (99,[])]
g3 :: (Int, Graph)
g3 = (0 :: Int, g3_edges)

dom_T2_g3 :: Assertion
dom_T2_g3 = assertEqual "dom #2"
              [(99,[0])]
              ( filter (\x -> fst x == 99) $ dom g3)

-- A successor need not have a key in the map: it is a node without
-- successors.
idom_keyless :: Assertion
idom_keyless = assertEqual "idom, successors without keys"
                [(1,1),(2,1),(3,1),(4,2)]
                (sort (idom (1, fromEdges [(1,2),(1,3),(2,4)])))

-- Nodes the root does not reach are left out, also when they have edges
-- into the part it reaches.
idom_unreachable :: Assertion
idom_unreachable = assertEqual "idom, unreachable nodes"
                    [(1,1),(2,1)]
                    (sort (idom (1, fromAdj [(1,[2]),(2,[]),(3,[2]),(4,[3,1])])))

idom_root_only :: Assertion
idom_root_only = assertEqual "idom, root without a key" [(7,7)] (idom (7, fromAdj []))

-----------------------------------------------------------------------------
-- Generated graphs, compared with a naive computation.

-- | Dominators and post-dominators of 'generatedCount' generated graphs
-- agree with 'naive'.
generated :: Assertion
generated = forM_ [1 .. generatedCount] $ \k -> do
  let rg@(r, g) = genGraph k
      rest = sort . filter ((/= r) . fst)
      name what = what ++ " of generated graph " ++ show k ++ ": " ++ show (r, toAdj g)
  assertEqual (name "idom") (naive rg) (rest (idom rg))
  assertEqual (name "ipdom") (naive (r, reversed g)) (rest (ipdom rg))
  assertEqual (name "domTree") (naive rg) (sort (parents (domTree rg)))
  assertEqual (name "pdomTree") (naive (r, reversed g)) (sort (parents (pdomTree rg)))

generatedCount :: Int
generatedCount = 3000

-- | Pseudo-random numbers below 2^30 from a seed. Written out here so that
-- the test suite needs no further package.
rands :: Int -> [Int]
rands = map (\s -> (s `shiftR` 33) .&. 0x3fffffff) . drop 1
      . iterate (\s -> s * 6364136223846793005 + 1442695040888963407)

-- | The k-th generated graph: up to 24 nodes.
--
-- Three shapes: random edges only (part of the graph is unreachable), a
-- spanning tree plus random edges (everything is reachable, as in a control
-- flow graph), and a star plus random edges. The nodes are named 0..n-1,
-- 1..n, or with gaps between the names. Every second graph has no keys for
-- the nodes without successors.
genGraph :: Int -> Rooted
genGraph k = case rands k of
  a : b : c : d : e : f : h : rs ->
    let n = 1 + a `mod` 24
        m = c `mod` (3 * n + 1)
        (ts, rs') = splitAt (n - 1) rs
        tree = case b `mod` 3 of
          0 -> []
          1 -> [ (t `mod` i, i) | (t, i) <- zip ts [1 ..] ]
          _ -> [ (0, i) | i <- [1 .. n - 1] ]
        extra = take m (pairs (map (`mod` n) rs'))
        rename = case d `mod` 3 of
          0 -> id
          1 -> (+ 1)
          _ -> \v -> v * (2 + e `mod` 6) + f `mod` 1000
        g = IM.fromListWith IS.union
              (  [ (rename v, IS.empty) | v <- [0 .. n - 1] ]
              ++ [ (rename v, IS.singleton (rename w)) | (v, w) <- tree ++ extra ])
    in (rename 0, if even h then g else IM.filter (not . IS.null) g)
  _ -> error "genGraph: rands is infinite"
  where
    pairs (x : y : zs) = (x, y) : pairs zs
    pairs _ = []

-- | The graph with every edge turned around.
reversed :: Graph -> Graph
reversed g = IM.fromListWith IS.union
  (  [ (v, IS.empty) | v <- IM.keys g ]
  ++ [ (w, IS.singleton v) | (v, ws) <- IM.toList g, w <- IS.toList ws ])

-- | Immediate dominators of the nodes reachable from the root, the root
-- left out, sorted. Computed by iterating the dominator sets to their fixed
-- point; slow, and simple enough to be trusted.
naive :: Rooted -> [(Node, Node)]
naive (r, g) = [ (v, idomOf v) | v <- IS.toList reach, v /= r ]
  where
    succs v = IM.findWithDefault IS.empty v g
    reach = go IS.empty [r]
    go s [] = s
    go s (x : xs)
      | IS.member x s = go s xs
      | otherwise = go (IS.insert x s) (IS.toList (succs x) ++ xs)
    preds v = [ u | u <- IS.toList reach, IS.member v (succs u) ]
    start = IM.fromList
      [ (v, if v == r then IS.singleton r else reach) | v <- IS.toList reach ]
    step d = IM.mapWithKey
      (\v s -> if v == r then s
               else IS.insert v (foldr1 IS.intersection [ d IM.! u | u <- preds v ]))
      d
    fixed d = let d' = step d in if d' == d then d else fixed d'
    doms = fixed start
    -- The strict dominators of v form a chain; the immediate one is the
    -- one that all the others dominate.
    idomOf v =
      let sd = IS.delete v (doms IM.! v)
      in case [ u | u <- IS.toList sd, IS.size (doms IM.! u) == IS.size sd ] of
           u : _ -> u
           [] -> error ("naive: no immediate dominator for " ++ show v)

-- applyDomFunctions :: Rooted
--                   -> ([(Node, Path)], [(Node, Path)], [(Node, Node)], [(Node, Node)], Tree Node, Tree Node)
-- applyDomFunctions g = (dom g, pdom g, idom g, ipdom g, domTree g, pdomTree g)

-- g0_expected :: ([(Node, Path)], [(Node, Path)], [(Node, Node)], [(Node, Node)], Tree Node, Tree Node)
-- g0_expected = (
--   [(2,[1]),(3,[1]),(4,[3,1]),(5,[4,3,1]),(6,[4,3,1]),(7,[4,3,1]),(8,[7,4,3,1]),(9,[8,7,4,3,1]),(10,[8,7,4,3,1])],
--   [(9,[1]),(8,[9,1]),(7,[8,9,1]),(4,[7,8,9,1]),(5,[7,8,9,1]),(6,[7,8,9,1]),(10,[7,8,9,1]),(3,[4,7,8,9,1]),(2,[3,4,7,8,9,1])],
--   [(10,8),(7,4),(9,8),(1,1),(8,7),(3,1),(4,3),(6,4),(5,4),(2,1)],
--   [(10,7),(8,9),(9,1),(7,8),(6,7),(5,7),(4,7),(3,4),(2,3),(1,1)],
  -- Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []},Node {rootLabel = 3, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []},Node {rootLabel = 7, subForest = [Node {rootLabel = 8, subForest = [Node {rootLabel = 9, subForest = []},Node {rootLabel = 10, subForest = []}]}]}]}]}]},
  -- Node {rootLabel = 1, subForest = [Node {rootLabel = 9, subForest = [Node {rootLabel = 8, subForest = [Node {rootLabel = 7, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 3, subForest = [Node {rootLabel = 2, subForest = []}]}]},Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []},Node {rootLabel = 10, subForest = []}]}]}]}]}
--   )

-- g1_expected :: ([(Node, Path)], [(Node, Path)], [(Node, Node)], [(Node, Node)], Tree Node, Tree Node)
-- g1_expected = (
    -- [(1,[0]),(2,[1,0]),(3,[1,0]),(7,[1,0]),(4,[3,1,0]),(5,[4,3,1,0]),(6,[4,3,1,0])],
    -- [],
    -- [(7,1),(6,4),(4,3),(5,4),(3,1),(2,1),(1,0),(0,0)],[(0,0)],
    -- Node {rootLabel = 0, subForest = [Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []},Node {rootLabel = 3, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []}]}]},
    -- Node {rootLabel = 7, subForest = []}]}]},Node {rootLabel = 0, subForest = []})

-- main :: IO ()
-- main = do
--     let g0_result = applyDomFunctions (1,g0)
--     let g1_result = applyDomFunctions (0,g1)
--     if g0_result == g0_expected && g1_result == g1_expected
--         then exitWith ExitSuccess
--         else exitWith $ ExitFailure 1



