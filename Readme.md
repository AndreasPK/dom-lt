# `dom-lt` [![Build Status](https://github.com/AndreasPK/dom-lt/workflows/Haskell-CI/badge.svg)](https://github.com/AndreasPK/dom-lt/actions) [![Hackage](https://img.shields.io/hackage/v/dom-lt.svg)](https://hackage.haskell.org/package/dom-lt)

A version of Matt Morrows dom-lt package.

Updated to work with newer dependencies.

Contains three dominator implementations:

## The Lengauer-Tarjan graph dominators algorithm

Has the best upper bound, but graphs rarely hit the worst case, making it typically slower than the alternatives.

## CHK-Iterative/SemiNCA dominator algorithm

Worse upper bound but significantly faster for "normal" graphs.
Usually around 2x faster for common graph shapes!

The SEMI-NCA dominator algorithm is used by LLVM and typically the fastest one.

## Other alternatives

The `fgl` package also contains a CHK-Iterative implementation. However in my benchmarks
it was about 10-20x **slower** than the version I looked at locally, hence my including
of this alternative in this package.