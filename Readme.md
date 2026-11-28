# `dom-lt` [![Build Status](https://github.com/AndreasPK/dom-lt/workflows/Haskell-CI/badge.svg)](https://github.com/AndreasPK/dom-lt/actions) [![Hackage](https://img.shields.io/hackage/v/dom-lt.svg)](https://hackage.haskell.org/package/dom-lt)

A version of Matt Morrows dom-lt package.

Updated to work with newer dependencies.

Contains three dominator implementations:

## The Lengauer-Tarjan graph dominators algorithm

Has the best upper bounder, but typically slower than the alternatives.

## CHK-Iterative/SemiNCA dominator algorithm

Worse upper bound but significantly faster for "normal" graphs,
up to 2x faster is not rare!

The SEMI-NCA dominator algorithm is used by LLVM and typically the fastest one.

