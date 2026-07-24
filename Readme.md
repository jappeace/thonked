[![https://jappieklooster.nl](https://img.shields.io/badge/blog-jappieklooster.nl-lightgrey)](https://jappieklooster.nl/tag/haskell.html)
[![Github actions build status](https://img.shields.io/github/actions/workflow/status/jappeace/thonked/nix.yaml?branch=master)](https://github.com/jappeace/thonked/actions)
[![Jappiejappie](https://img.shields.io/badge/discord-jappiejappie-black?logo=discord)](https://discord.gg/Hp4agqy)

> I got that reference.

What does a suspended function actually look like on the GHC heap,
and what happens to it when you force it the way the old
`NFData (a -> b)` instance of deepseq did?

This project investigates
[deepseq issue #16](https://github.com/haskell/deepseq/issues/16),
which argues `instance NFData (a -> b)` cannot be implemented
properly: `rnf` on a function can only force the function value
itself to WHNF, it can never reach the thunks captured inside the
function's closure environment. The instance survives to this day as
`rnf = rwhnf`, carrying a `{-# DEPRECATED #-}` pragma since deepseq
1.5.2.0 (emitted on GHC >= 9.10).

## What it does

The executable re-executes itself as a
[ghc-debug](https://gitlab.haskell.org/ghc/ghc-debug) instrumented
debuggee which builds a suspended function:

```haskell
suspendedFunction = binaryOperation (sum [1 .. 100_000])
-- binaryOperation is (+) behind an opaque IO boundary, see below
```

and then photographs the heap graph of that closure from a debugger
process at three moments:

1. `suspended`: freshly built, the partial application itself is a
   `THUNK` pointing at the unevaluated `sum` thunk.
2. `after-whnf`: after `rwhnf` (exactly what the deprecated
   instance's `rnf = rwhnf` does), the root becomes a `PAP` but the
   captured `sum` is *still* a `THUNK`. This is the issue in one
   picture: "fully forced" according to the instance, yet
   unevaluated work remains reachable.
3. `after-apply`: after really applying the function, the captured
   thunk collapses into a plain `Int` constructor.

## Measured findings (GHC 9.10.3, ghc-debug 0.7)

With the opaque operation, the three photographs (closure type census
of everything reachable from the saved closure, depth 6):

```
suspended:   root THUNK_2_0, census: 1 THUNK_2_0, 8 THUNK_STATIC,
             24 FUN_STATIC, 17 CONSTR*, ~900 bytes reachable
             (the Foldable dictionary and call stack baggage of sum)
after-whnf:  root BLACKHOLE -> PAP, census STILL contains THUNK_1_0:
             t3(24 bytes) = _thunk{ Foldable dict } (I# 100000)
             the suspended sum survived "forcing to normal form"
after-apply: root PAP, census: PAP + FUN_STATIC + I# 5000050000,
             56 bytes total, zero thunks
```

Bonus discovery: written literally as `(+) (sum [1 .. 100_000])`, GHC
eta-expands the partial application even at `-O0`, so the "suspended
function" is born as a `FUN_1_0` (never a thunk) and `rwhnf` is a
byte-for-byte no-op: the suspended and after-whnf photographs are
identical. Both variants show why the instance was unimplementable:
no amount of `seq` on a function value reaches the thunks captured in
its environment.

## Running

```
nix-shell
cabal run exe
```

The test suite asserts the phase transitions:

```
cabal test
```
