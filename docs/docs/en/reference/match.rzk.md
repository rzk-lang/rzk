# Pattern matching

The `match` expression eliminates a value of an inductive type declared with [`#data`](commands/data.rzk.md), with one branch per constructor. It is notation for the generated eliminators, in the Epigram discipline[^epigram] recently revived by Project Pterodactyl[^ptero]: typechecking elaborates every `match` into an application of `ind-<name>` (or `rec-<name>`, when the goal does not depend on the scrutinee), so computation and termination behave exactly as they do for the eliminators.

```rzk
#lang rzk-1

#data nat := zero | suc (n : nat)
```

A branch names a constructor and binds one variable per *method argument*: the constructor's fields, then one induction hypothesis per recursive field, in order. The branch arrow is `⇒` (ASCII `=>`).

```rzk
#define plus
  ( n m : nat)
  : nat
  := match n
      ( zero ⇒ m
      | suc k ih ⇒ suc ih)
```

Here `ih` stands for `plus k m`, the result of the recursion on `k`. Recursion happens only through the induction hypotheses, so every `match` terminates by construction. Computation is definitional:

```rzk
#define plus-two-two
  : plus (suc (suc zero)) (suc (suc zero)) =_{nat} suc (suc (suc (suc zero)))
  := refl
```

Branches must be in bijection with the constructors: every constructor appears exactly once (in any order), with exactly as many binders as its method takes. There are no nested patterns and no wildcards.

The [experimental directed HIT](commands/data.rzk.md#experimental-directed-hits) rules bind the ordinary fields of a vertex or cell in declaration order. A cell branch has one more binder for its point argument. On each face, the result must agree with the branch for the constructor named there.

## Modal matching

The form `match μ x (...)` checks the scrutinee `x` under modality `μ` and
uses the eliminator generated for that modality. Every datatype `D` generates
`ind-D` and `rec-D` for the identity modality. Non-recursive datatypes without
path constructors also generate `ind-op-D`/`rec-op-D` and `ind-b-D`/`rec-b-D`.
These eliminators for the left adjoints `ᵒᵖ` and `♭` are available for
[directed HITs](commands/data.rzk.md#experimental-directed-hits) as well.
Since `♯` does not preserve coproducts, `ind-sharp-D` and `rec-sharp-D` require
exactly one constructor in addition to the restrictions above.

```rzk
#data Box := box (value : Unit)

#define modal-unbox (x :♯ Box)
  : ♯ Unit
  := match ♯ x
       ( box value ⇒ mod ♯ value)
```

If a constructor field was declared under modality `ν`, its binder in the
modal eliminator and the corresponding branch variable use `μ · ν`.
Datatype parameters, indices, shape fields, and their guards also inherit `μ`.
For a directed cell, each face guard `φ` becomes `μ φ` in the method type.
For example, the branch for an edge in `match ᵒᵖ` must agree with the source
branch under `ᵒᵖ (t ≡ 0₂)` and the target branch under `ᵒᵖ (t ≡ 1₂)`.

The explicit-motive spelling is `match μ x into motive (...)`. For a
non-indexed datatype `D`, the motive has type `(z :_μ D) → U`. For an indexed
datatype, every binder in the motive telescope inherits `μ`, so its type is
`(i :_μ I) → (z :_μ D i) → U` for one plain index. Datatypes with path constructors
and recursive datatypes generate only `ind-D` and `rec-D`.

Since a bare modality immediately after `match` selects this form, parenthesise
a modality-prefixed scrutinee when writing an ordinary match, for example
`match (mod ♭ x) (...)`.

## The motive

A `match` used in checking position takes its motive from the expected type: when the scrutinee is a variable, that variable is abstracted out of the goal, so the branches see the goal at each constructor. This gives dependent matching by substitution:

```rzk
#define plus-zero
  ( n : nat)
  : plus zero n =_{nat} n
  := refl

#define zero-plus
  ( n : nat)
  : plus n zero =_{nat} n
  := match n
      ( zero ⇒ refl
      | suc k ih ⇒
          idJ
            ( nat , plus k zero
            , \ z q → suc (plus k zero) =_{nat} suc z
            , refl , k , ih))
```

In the `suc` branch the goal is `plus (suc k) zero =_{nat} suc k` and the hypothesis `ih : plus k zero =_{nat} k` is available; path induction over `ih` turns it into the congruence for `suc` that finishes the proof.

When the scrutinee is not a variable, the motive is constant: the goal must not depend on the scrutinee. Finally, an explicit motive can be written after `into`. It is the *family* the match eliminates into, applied to the indices and the scrutinee:

```rzk
#define plus'
  ( n m : nat)
  : nat
  := match n into (\ _ → nat)
      ( zero ⇒ m
      | suc k ih ⇒ suc ih)
```

A `match` without `into` is only accepted where its type is already known. In inference position (e.g. under `#compute`), write the motive explicitly.

## The convoy pattern

To let a branch use a hypothesis *at the refined scrutinee*, make the motive a function type and apply the match to the hypothesis afterwards (the convoy pattern of Coq folklore[^cpdt]). For example, with

```rzk
#data bool := false | true

#define not
  ( b : bool)
  : bool
  := match b
      ( false ⇒ true
      | true ⇒ false)
```

a proof of `C (not (not b))` from `h : C b` cannot match on `b` directly: in the `true` branch the goal becomes `C (not (not true))`, but `h` still has type `C b` for the un-refined `b`. Threading `h` through the motive refines both at once:

```rzk
#define convoy
  ( C : bool → U)
  ( b : bool)
  ( h : C b)
  : C (not (not b))
  := (match b into (\ b' → C b' → C (not (not b')))
        ( false ⇒ \ h' → h'
        | true ⇒ \ h' → h')) h
```

In each branch the argument `h'` has type `C` at the constructor, and `C (not (not true))` computes to `C true`, so the identity suffices.

## Indexed families

Matching on a value of an indexed family works the same way. An `into` motive abstracts the indices before the scrutinee:

```rzk
#data vec
  ( A : U)
  : nat → U
  :=
    nil : vec A zero
  | cons (n : nat) (x : A) (xs : vec A n) : vec A (suc n)

#define vlen
  ( A : U)
  ( n : nat)
  ( xs : vec A n)
  : nat
  := match xs
      ( nil ⇒ zero
      | cons k x tail ih ⇒ suc ih)
```

The motive may use the indices. For instance, the safe head on `vec A (suc n)` computes its motive by a nested match on the index, so the `nil` branch is asked for a `Unit` and the `cons` branch for an `A`:

```rzk
#define vhead
  ( A : U)
  ( n : nat)
  ( xs : vec A (suc n))
  : A
  := match xs into (\ k v → match k (zero ⇒ Unit | suc j jh ⇒ A))
      ( nil ⇒ unit
      | cons k x tail ih ⇒ x)
```

When the goal depends on the indices of a variable scrutinee, the built motive keeps the indices fixed, which is usually not what the induction needs. Write the dependent motive with `into` in that case.

## Higher inductive types

`match` extends to path constructors unchanged, as notation for the eliminators. A branch for a path constructor is checked against the corresponding method type, which depends on the point branches. With a goal that does not mention the scrutinee the match elaborates through `rec`, so the `loop` branch below is checked against `base = base`, the equation the `base` branch determines:

```rzk
#data S¹
  :=
    base
  | loop : base =_{S¹} base

#define S¹-id
  ( x : S¹)
  : S¹
  := match x (base ⇒ base | loop ⇒ loop)
```

Nothing computes definitionally on a path constructor; the generated `compute-` rules are the propositional substitute (see [`#data`](commands/data.rzk.md)).

[^epigram]: Conor McBride and James McKinna. _The view from the left._ Journal of Functional Programming 14(1), pp. 69–111, 2004. <https://doi.org/10.1017/S0956796803004829>

[^ptero]: Jon Sterling. _Is it time for a new proof assistant?_ Talk at the Homotopy Type Theory Electronic Seminar Talks (HoTTEST), 25 September 2025. <https://www.youtube.com/watch?v=7oBkEbKJvnE>

[^cpdt]: Adam Chlipala. _Certified Programming with Dependent Types._ MIT Press, 2013. <http://adam.chlipala.net/cpdt/> — the convoy pattern is named in §8.4 (Dependently Typed Red-Black Trees) of Chapter 8, More Dependent Types, <http://adam.chlipala.net/cpdt/html/MoreDep.html>.
