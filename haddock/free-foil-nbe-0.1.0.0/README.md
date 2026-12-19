# free-foil-nbe

Normalisation by evaluation (NbE) for languages defined with
[free-foil](https://hackage.haskell.org/package/free-foil).
A language supplies a signature bifunctor, a binder type, and an `Eval`
instance with its elimination rules. The library provides the semantic
domain, evaluation, readback, and conversion checking.

This realises the generic closure that the Free Foil paper (Kudasov,
Shakirova, Shalagin, Tyulebaeva, [ICCQ 2024](https://arxiv.org/abs/2405.16384))
left as future work.

## Normalisation and conversion

For example, consider the term `λf. (λx. x) f`. Its weak-head normal form
is the term itself, since `whnf` stops at the binder. Its normal form is
`λf. f`, since `nf` also reduces the application in the body.

For a language that needs no information beyond the scope, we can use
`NoContext`. Given terms `t` and `u` in the same scope, we can write

```haskell
{-# LANGUAGE FlexibleContexts #-}

import FreeFoil.NbE (NoContext (..), nf, whnf)
import FreeFoil.NbE.Conversion (convertible)

normalise scope t = nf scope NoContext t
weakHead scope t = whnf scope NoContext t
equal scope t u = convertible scope NoContext t u
```

Conversion compares values without first reading them back. A language
can specify η laws with `etaMatchWith`. For example, with η for functions,
`λx. f x` and `f` are convertible even though `nf` does not contract the
abstraction.

See the [lambda-pi example](https://github.com/p50000/free-foil-NBE/blob/055b09455af95538f3ad9036708d488c88344d03/demo/LambdaPi.hs)
for an `Eval` instance and the specialisation pragmas for this language.

## Modules

- `FreeFoil.NbE` defines `Value`, `Eval`, evaluation (`eval`), readback
  (`quote`), and the normalisers `nf` and `whnf`.
- `FreeFoil.NbE.Conversion` compares values (`conv`) or terms
  (`convertible`, `convertibleUnder`).
- `FreeFoil.NbE.Definitions` provides a context of non-recursive
  definitions. Readback can keep defined names or unfold their bodies.
- `FreeFoil.NbE.Sum` combines the evaluation rules of language fragments
  into an `Eval` instance for their sum.
- `FreeFoil.NbE.Annotated` evaluates annotated terms with the rules of
  their underlying fragments, ignoring the annotations.

## Limitations

- Normalisation need not terminate on ill-typed terms. The library does
  not check types.
- With free-foil 0.6.1, substitution into a suspended body does not reach
  terms stored in nested binders. For example, in
  `(λ(A : U₁). λ(y : U₀). λ(x : A). x) U₀`, `whnf` can leave `A` out of
  scope in the type of `x`. See [the example with typed binders](https://github.com/p50000/free-foil-NBE/pull/53).
- Terms and values share a signature. A language cannot introduce value
  constructors absent from its syntax.
- Readback preserves foil identifiers, so α-equivalent normal forms may
  print differently.

## Building the library

```sh
cabal build
cabal haddock
```

The [development checkout for this version](https://github.com/p50000/free-foil-NBE/tree/055b09455af95538f3ad9036708d488c88344d03)
also includes the demonstration languages, tests, and benchmarks. In that
checkout, run `cabal build all` followed by `cabal test all`.

## References

- D. T. Christiansen. *Checking dependent types with normalization by
  evaluation: a tutorial.* [davidchristiansen.dk/tutorials/nbe](https://davidchristiansen.dk/tutorials/nbe/).
  The evaluate-then-quote structure.
- A. Kovács. [elaboration-zoo](https://github.com/AndrasKovacs/elaboration-zoo)
  and [smalltt](https://github.com/AndrasKovacs/smalltt). The eager-values
  domain with one suspension point per binder.
- A. Abel. *Normalization by evaluation: dependent types and impredicativity.*
  Habilitation, 2013. Type-directed readback and the distinction between
  neutral and normal values.
- U. Berger and H. Schwichtenberg. *An inverse of the evaluation functional
  for typed λ-calculus.* LICS 1991. The origin of NbE.
- N. Kudasov, R. Shakirova, E. Shalagin, K. Tyulebaeva. *Free Foil:
  generating efficient and scope-safe abstract syntax.* ICCQ 2024.
  [arXiv:2405.16384](https://arxiv.org/abs/2405.16384). The syntax, and the
  sketch this library realises.
