# Changelog

## 0.1.0.0

First release.

- Define the elimination rules of a language in an `Eval` instance and
  normalise its terms with `nf` or `whnf`.
- Check conversion with language-specific η laws and equations supplied
  by the context (`relateMismatch`).
- Evaluate terms in a context of non-recursive definitions, with a choice
  of folded or unfolded readback.
- Combine evaluation rules for sums of language fragments and reuse them
  for annotated terms.
