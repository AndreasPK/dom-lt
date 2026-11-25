## Unreleased

 - Performance: on GHC's control flow graphs `idom` takes about 0.3 of the
   time it took before, `dom` 0.35 to 0.4. The nodes are numbered by one
   depth-first search instead of prune, rename and reverse passes, the
   bucket of a node is taken and cleared in one step, and the internal
   state monad uses the one-shot trick.
 - Fixed: a graph in which a successor has no key in the map (as
   `fromEdges` builds them) made the algorithm write past its arrays.
   Such a successor is now a node without successors.
 - The order of the pairs returned by `idom` and `ipdom` changed. It was
   and is not specified.
 - The successor sets of nodes the root does not reach are no longer
   evaluated.

## Changes in version 0.2.4

 - Raise support window to 7.10.3
 - Some performance improvements

## Changes in version 0.2.3

- Support GHC >= 7.4 by conditionally removing  strictness features (the `Strict` flag and strict `IntMap`s) for GHC versions < 8.

## Changes in version 0.2.2.1

- Adjust codebase for ! parsing changes.

## Changes in version 0.2.2

* Fixed #2. Another bug that resulted in incorrect results
  for some inputs.

## Changes in version 0.2.1

* Fixed a bug that resulted in incorrect results.

## Changes in version 0.2.0

* Better performance!
* Major bump because of strictness changes.
* Functions are now slightly stricter.
  In the past the successor list of nodes unreachable from the root wasn't evaluated.
  This is no longer the case and they will be evaluated.
  Moving forward users should expect all inputs to be evaluated unless stated otherwise.
* Requires GHC >= 8.0 to build (base dependency)
* Requires containers >= 0.5
* Exchanged the deprecated container functions with their replacements.
* Replaced a few right folds with strict left folds.
* Commented out/removed some unused code.
* Replaced mapsnd and swap with variants from base.
* Add very simplistic benchmark/test suites.
