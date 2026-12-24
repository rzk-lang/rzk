# Holes

!!! info "Since version `0.9.0`"

A _hole_ is a part of a term that has been left unwritten. Holes support
incremental proof development. We leave a `#!rzk ?` where a subterm should go,
ask Rzk what is expected there, and fill it in once we know what to write. This
is the term-mode analogue of the interactive, hole-driven development of Agda.

A hole is written as a question mark. For example, the body of the following
definition is a single hole:

```rzk
#define swap
  : (A : U) -> (B : U) -> (Σ (_ : A) , B) -> Σ (_ : B) , A
  := \ A B p -> ?
```

A hole may be named by appending an identifier to the question mark. This is
convenient when a term has several of them:

```rzk
#lang rzk-1
#define swap
  : (A : U) -> (B : U) -> (Σ (_ : A) , B) -> Σ (_ : B) , A
  := \ A B p -> (?b , ?a)
```

## Where holes are allowed

A hole is allowed only where its type is already known, that is, in _checking
position_, where Rzk checks a term against an expected type. The body of a
`#!rzk #define` with a type annotation is such a position. So is each component
of a pair, each branch of a `#!rzk recOR`, and the like.

A hole in _inference position_, where Rzk would have to guess its type, is
rejected. For example, a hole used as a function has no known type:

```rzk
-- error: cannot infer the type of a hole
#define bad
  : (A : U) -> A -> A
  := \ A x -> ? x
```

Rzk does not introduce metavariables, so it never guesses the type of a hole.
Each hole is annotated with its expected type. With `#!sh --allow-holes`, some
unification and tope obligations involving holes are deferred; filling the holes
may reveal further errors.

## Holes are errors by default

By default, `#!sh rzk typecheck` reports every hole as an error. Finished work
should not contain holes. This is the behaviour we want for a completed
formalisation and for continuous integration, where a file with an unfilled
hole must not check.

```sh
$ rzk typecheck swap.rzk
...
found an unsolved hole ?b
expected type (goal):
  B
```

## Inspecting a hole

To work _with_ holes, we pass `#!sh --allow-holes`. In this mode Rzk accepts the
holes and prints, for each one, its expected type (the _goal_) together with the
local context:

```sh
$ rzk typecheck --allow-holes swap.rzk
Hole ?b at swap.rzk:4:18
  Goal: B
  A : U
  B : U
  p : Σ (_ : A), B
Hole ?a at swap.rzk:4:23
  Goal: A
  A : U
  B : U
  p : Σ (_ : A), B
Everything is ok!
```

NbE lists the cube variables, then the term variables. Each tope assumption
starts with `tope:`.

Under a [modality](modalities.rzk.md), an entry that cannot be used at the hole
is still listed, marked with `×` and followed by its declared modality and the
locks accumulated since, for example `× B : U  [modality: ᵒᵖ, locks: _id]`. The
same applies to a tope assumption that is not in force. A usable entry with a
modality other than `_id` shows the suffix without the mark.

Only _local_ hypotheses are shown. The global environment, that is every
previous definition, is deliberately excluded, so that the goal stays readable
even inside a large development.

NbE may keep a definition folded in the goal. For example, if
`#!rzk #def X : U := Unit`, a hole of type `#!rzk X` can have `Goal: X`.

For a pair pattern such as `#!rzk \ (x , y) -> ...`, NbE lists `x` and `y`
separately, each with its own type.

!!! note "Fun fact"

    Before holes were available, a common trick to see an expected type was to
    write `#!rzk U` in place of the missing term and read the type error. Since
    `#!rzk U` seldom has the expected type, Rzk reported the type it expected
    there, which served as a makeshift goal.

## JSON diagnostics

The command `#!sh rzk typecheck --json` writes a JSON array of diagnostics to
stdout and progress messages to stderr. An error makes the command exit with
a non-zero status. A hole has severity `#!json "warning"`, so holes alone do
not cause the command to fail.

Rzk reports `#!json "input-error"` if it cannot read a source file, a file
pattern matches nothing, or `rzk.yaml` is invalid or has an empty `include`
list. The `location.file` field names the file or pattern. For a pattern
from `rzk.yaml`, it names `rzk.yaml` and the message gives the pattern.
Both `line` and `column` are `null`.

If parsing fails, Rzk stops before typechecking and reports the first syntax
error with code `#!json "parse-error"`. The location gives the file name or
`<stdin>`. If the parser supplies no position, `line` and `column` are `null`.

Each diagnostic carries a severity, a stable `#!json "code"`, a source
`#!json "location"`, and a rendered `#!json "message"`. A hole additionally
carries its structured goal and context under `#!json "hole"`:

```json
{
  "code": "hole",
  "severity": "warning",
  "location": { "file": "swap.rzk", "line": 4, "column": 18 },
  "message": "Hole ?b at swap.rzk:4:18\n  Goal: B\n  A : U\n  B : U\n  p : Σ (_ : A), B\n",
  "hole": {
    "name": "b",
    "goal": "B",
    "termVars": [
      { "name": "A", "type": "U", "modality": "_id", "locks": "_id", "accessible": true },
      { "name": "B", "type": "U", "modality": "_id", "locks": "_id", "accessible": true },
      { "name": "p", "type": "Σ (_ : A), B", "modality": "_id", "locks": "_id", "accessible": true }
    ],
    "cubeVars": [],
    "topes": [],
    "topeInfo": [],
    "shape": null
  }
}
```

Each term and cube variable carries its declared `#!json "modality"`, the
`#!json "locks"` accumulated since, and whether it is `#!json "accessible"` at
the hole. `#!json "topes"` lists the tope assumptions in force, as strings.
`#!json "topeInfo"` lists all tope assumptions, each as an object with
`#!json "tope"` and the same three fields.

When Rzk can suggest an edit, the diagnostic includes a `#!json "fixes"`
array. For example, if `≥` is unbound in `t ≥ s`, the array contains
an edit like this one.

```json
{
  "title": "Swap operands and use ≤",
  "range": { "start": [2, 29], "end": [2, 34] },
  "replacement": "s ≤ t"
}
```

Each edit replaces a range in the same file. Lines and columns start at one.
The end position is exclusive. A tab advances to the next eight-column tab stop.

The language server offers the same edits as Quick Fixes while the open
document matches the checked source. NbE also offers to simplify shape
restrictions, e.g. `(t : 2 | I t)` to `(t : I)`.

## Tooling

The same goal-and-context information is available to tools as structured data,
not only as text. Editors and the Rzk playground can therefore show the goal and
context at a hole, and update them as the term is edited. The language server
reports each hole as a warning carrying its goal and context, following the
yellow "unsolved" highlight of Agda.

## Limitations

- A hole takes the type expected of it. It cannot yet be _refined_ by writing a
  partial term inside it, as the `#!agda {! ... !}` of Agda allows. We plan to
  add this.
