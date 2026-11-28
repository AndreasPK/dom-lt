{-# LANGUAGE CPP #-}

#if __GLASGOW_HASKELL__ >= 800
{-# OPTIONS_GHC -Wno-missing-signatures #-}
#endif

module Main (main) where

import Data.Graph.Dom as G
import qualified Data.Graph.Dom.SemiNCA as SemiNCA
import qualified Data.Graph.Dom.CHKIterative as Iterative
import Data.Tree
import System.Exit

import qualified Data.IntMap as IM
import qualified Data.IntSet as IS
import Data.List (maximumBy, sort)
import Data.Ord (comparing)

import Test.HUnit hiding (Node,Path)
import Test.QuickCheck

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

-- | One dominator implementation: every function of the library interface
-- that the generated tests exercise.
data DomImpl = DomImpl
  { implName     :: String
  , implIdom     :: Rooted -> [(Node, Node)]
  , implIpdom    :: Rooted -> [(Node, Node)]
  , implDom      :: Rooted -> [(Node, Path)]
  , implPdom     :: Rooted -> [(Node, Path)]
  , implDomTree  :: Rooted -> Tree Node
  , implPdomTree :: Rooted -> Tree Node
  }

domImpls :: [DomImpl]
domImpls =
  [ DomImpl "lt-balanced" idom ipdom dom pdom domTree pdomTree
  , DomImpl "semi-nca"    SemiNCA.idom    SemiNCA.ipdom    SemiNCA.dom    SemiNCA.pdom    SemiNCA.domTree    SemiNCA.pdomTree
  , DomImpl "iterative"   Iterative.idom  Iterative.ipdom  Iterative.dom  Iterative.pdom  Iterative.domTree  Iterative.pdomTree
  ]

tests :: Test
tests =
  TestList $
    concatMap implTests domImpls ++
    map TestCase [generated, generatedVariants]

g0_rooted, g1_rooted :: Rooted
g0_rooted = (1,g0)
g1_rooted = (0,g1)

-- | The fixed HUnit cases, run against every implementation.
implTests :: DomImpl -> [Test]
implTests i = map TestCase
  [ assertEqual (n ++ " dom g0")
        [(2,[1]),(3,[1]),(4,[3,1]),(5,[4,3,1]),(6,[4,3,1]),(7,[4,3,1]),(8,[7,4,3,1]),(9,[8,7,4,3,1]),(10,[8,7,4,3,1])]
        (implDom i g0_rooted)
  , assertEqual (n ++ " dom g1")
        [(1,[0]),(2,[1,0]),(3,[1,0]),(7,[1,0]),(4,[3,1,0]),(5,[4,3,1,0]),(6,[4,3,1,0])]
        (implDom i g1_rooted)
  , assertEqual (n ++ " pdom g0")
        [(9,[1]),(8,[9,1]),(7,[8,9,1]),(4,[7,8,9,1]),(5,[7,8,9,1]),(6,[7,8,9,1]),(10,[7,8,9,1]),(3,[4,7,8,9,1]),(2,[3,4,7,8,9,1])]
        (implPdom i g0_rooted)
  , assertEqual (n ++ " pdom g1")
        []
        (implPdom i g1_rooted)
  -- No guaranteed order, so we sort before comparing.
  , assertEqual (n ++ " ipdom g0")
        (sort [(10,7),(8,9),(9,1),(7,8),(6,7),(5,7),(4,7),(3,4),(2,3),(1,1)])
        (sort (implIpdom i g0_rooted))
  , assertEqual (n ++ " ipdom g1")
        [(0,0)]
        (implIpdom i g1_rooted)
  , assertEqual (n ++ " domTree g0")
        (  Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []},Node {rootLabel = 3, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []},Node {rootLabel = 7, subForest = [Node {rootLabel = 8, subForest = [Node {rootLabel = 9, subForest = []},Node {rootLabel = 10, subForest = []}]}]}]}]}]}  )
        (implDomTree i g0_rooted)
  , assertEqual (n ++ " domTree g1")
        (  Node {rootLabel = 0, subForest = [Node {rootLabel = 1, subForest = [Node {rootLabel = 2, subForest = []},Node {rootLabel = 3, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []}]}]}, Node {rootLabel = 7, subForest = []}]}]}  )
        (implDomTree i g1_rooted)
  , assertEqual (n ++ " pdomTree g0")
        (  Node {rootLabel = 1, subForest = [Node {rootLabel = 9, subForest = [Node {rootLabel = 8, subForest = [Node {rootLabel = 7, subForest = [Node {rootLabel = 4, subForest = [Node {rootLabel = 3, subForest = [Node {rootLabel = 2, subForest = []}]}]},Node {rootLabel = 5, subForest = []},Node {rootLabel = 6, subForest = []},Node {rootLabel = 10, subForest = []}]}]}]}]}  )
        (implPdomTree i g0_rooted)
  , assertEqual (n ++ " pdomTree g1")
        (  Node {rootLabel = 0, subForest = []}  )
        (implPdomTree i g1_rooted)
  , assertEqual (n ++ " dom #2 g3")
        [(99,[0])]
        (filter (\x -> fst x == 99) (implDom i g3))
  -- Nodes not listed as vertices, but only as successors.
  , assertEqual (n ++ " idom keyless")
        [(1,1),(2,1),(3,1),(4,2)]
        (sort (implIdom i (1, fromEdges [(1,2),(1,3),(2,4)])))
  -- Nodes unreachable from the root can't dominate anything.
  , assertEqual (n ++ " idom unreachable")
        [(1,1),(2,1)]
        (sort (implIdom i (1, fromAdj [(1,[2]),(2,[]),(3,[2]),(4,[3,1])])))
  , assertEqual (n ++ " idom root only")
        [(7,7)]
        (implIdom i (7, fromAdj []))
  ]
  where n = implName i

g3_edges :: Graph
g3_edges = fromAdj [(0,[3,6]), (3,[8,9]), (6,[99]), (8,[11]), (9,[16]), (11,[99]), (12,[99]), (13,[99]), (16,[12,13]), (99,[])]
g3 :: (Int, Graph)
g3 = (0 :: Int, g3_edges)

-----------------------------------------------------------------------------
-- Generated graphs, compared with a naive computation.

-- | Test generated graphs by checking implementations vs naive impl.
generated :: Assertion
generated = do
  res <- quickCheckWithResult args prop_naive
  assertBool ("generated graphs:\n" ++ output res) (isSuccess res)
  where
    args = stdArgs { maxSuccess = generatedCount
                   , chatty = False }

prop_naive :: TestGraph -> Property
prop_naive (TestGraph rg@(r, g)) = conjoin
  [ counterexample "idom" (naive rg === rest (idom rg))
  , counterexample "ipdom" (naive (r, reversed g) === rest (ipdom rg))
  , counterexample "domTree" (naive rg === sort (parents (domTree rg)))
  , counterexample "pdomTree" (naive (r, reversed g) === sort (parents (pdomTree rg)))
  ]
  where
    rest = sort . filter ((/= r) . fst)

-- | All implementations agree with 'naive'.
generatedVariants :: Assertion
generatedVariants = do
  res <- quickCheckWithResult args prop_variants
  assertBool ("generated graphs, variants:\n" ++ output res) (isSuccess res)
  where
    args = stdArgs { maxSuccess = generatedCount
                   , chatty = False }

prop_variants :: TestGraph -> Property
prop_variants (TestGraph rg@(r, g)) = conjoin $ concat
  [ [ counterexample (implName i ++ " idom")     (naive rg === rest (implIdom i rg))
    , counterexample (implName i ++ " ipdom")    (naive (r, reversed g) === rest (implIpdom i rg))
    , counterexample (implName i ++ " dom")      (naiveDom rg === sort (implDom i rg))
    , counterexample (implName i ++ " pdom")     (naiveDom (r, reversed g) === sort (implPdom i rg))
    , counterexample (implName i ++ " domTree")  (naive rg === sort (parents (implDomTree i rg)))
    , counterexample (implName i ++ " pdomTree") (naive (r, reversed g) === sort (parents (implPdomTree i rg)))
    ]
  | i <- domImpls ]
  where
    -- The dom-lt implementation gives root as the dominator, while naive filters root, so we filter here too ...
    rest = sort . filter ((/= r) . fst)

generatedCount :: Int
generatedCount = 3000

-- | A rooted graph for QuickCheck.
newtype TestGraph = TestGraph Rooted

instance Show TestGraph where
  show (TestGraph (r, g)) = show (r, toAdj g)

instance Arbitrary TestGraph where
  arbitrary = TestGraph <$> genGraph
  shrink (TestGraph (r, g)) = map TestGraph $
       -- Drop a node other than the root, with the edges into it.
       [ (r, IS.delete v <$> IM.delete v g) | v <- IM.keys g, v /= r ]
       -- Drop a single edge.
    ++ [ (r, IM.adjust (IS.delete w) v g) | (v, ws) <- IM.toList g, w <- IS.toList ws ]

-- | A graph of up to 40 nodes.
--
-- Use a spanning tree, star, or unconnected nodes and then add random edges.
genGraph :: Gen Rooted
genGraph = do
  n <- choose (1, 40)
  let node = choose (0, n - 1)
  tree <- oneof
    [ pure []
    -- spanning tree
    , mapM (\i -> flip (,) i <$> choose (0, i - 1)) [1 .. n - 1]
    -- tree
    , pure [ (0, i) | i <- [1 .. n - 1] ]
    ]
  extra <- resize (3 * n) (listOf ((,) <$> node <*> node))
  k <- choose (1, 3)
  o <- choose (0, 2)
  keyless <- arbitrary
  let rename v = k * v + o
      g = fromEdges [ (rename v, rename w) | (v, w) <- tree ++ extra ]
      nodes = IM.fromList [ (rename v, IS.empty) | v <- [0 .. n - 1] ]
  -- We test graphs that list their nodes explicitly and those only giving them
  -- implicitly via edges.
  return (rename 0, if keyless then g else IM.unionWith IS.union g nodes)

-- | The graph with every edge turned around.
reversed :: Graph -> Graph
reversed g = IM.fromListWith IS.union
  (  [ (v, IS.empty) | v <- IM.keys g ]
  ++ [ (w, IS.singleton v) | (v, ws) <- IM.toList g, w <- IS.toList ws ])

-- | Immediate dominators of the nodes reachable from the root, the root
-- left out, sorted. Straight from the definition: @d@ dominates @v@ when
-- @v@ can no longer be reached from the root once @d@ is removed.
--
-- Used as a trivial baseline for correctness.
-- simple enough to be trusted.
naive :: Rooted -> [(Node, Node)]
naive (r, g) = [ (v, idomOf v) | v <- IS.toList reach, v /= r ]
  where
    reach = reachableWithout (const False)
    -- Reachable from the root without passing through a blocked node.
    reachableWithout blocked = go IS.empty [r]
      where
        go seen [] = seen
        go seen (v : vs)
          | blocked v || IS.member v seen = go seen vs
          | otherwise = go (IS.insert v seen) (IS.toList (IM.findWithDefault IS.empty v g) ++ vs)
    reachWithout = IM.fromSet (\d -> reachableWithout (== d)) reach
    strictDoms = IM.fromSet
      (\v -> IS.filter (\d -> d /= v && not (IS.member v (reachWithout IM.! d))) reach)
      reach
    -- The strict dominators of v form a chain from the root down to v. The
    -- immediate one is the lowest, the one with the most strict dominators.
    idomOf v = maximumBy (comparing (IS.size . (strictDoms IM.!))) (IS.toList (strictDoms IM.! v))

-- | Dominator paths straight from 'naive': follow the idom chain up to the root.
naiveDom :: Rooted -> [(Node, Path)]
naiveDom rg@(r, _) = [ (v, go v) | (v, _) <- (r, r) : naive rg, v /= r ]
  where
    go v = case lookup v ((r, r) : naive rg) of
      Just d | d /= v -> d : go d
      _               -> []




