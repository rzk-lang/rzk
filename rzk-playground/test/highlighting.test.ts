import assert from 'node:assert/strict'
import { test } from 'node:test'
import { highlightTree, tagHighlighter, tags as t } from '@lezer/highlight'
import { language } from '../src/editor/parser'

const highlighter = tagHighlighter([
    { tag: t.moduleKeyword, class: 'language' },
    { tag: t.definitionKeyword, class: 'command' },
    { tag: t.keyword, class: 'keyword' },
    { tag: t.operatorKeyword, class: 'operator' },
    { tag: t.modifier, class: 'modality' },
    { tag: t.constant(t.variableName), class: 'constructors' },
    { tag: t.special(t.variableName), class: 'hole' },
    { tag: t.variableName, class: 'name' },
    { tag: t.typeName, class: 'builtin' },
    { tag: t.comment, class: 'comment' },
    { tag: t.string, class: 'string' }
])

function highlights(source: string) {
    const doc = '#lang rzk-1\n' + source
    const tree = language.parser.parse(doc)
    tree.iterate({
        enter(node) {
            assert.ok(!node.type.isError, `Parse error at ${doc.slice(node.from)}`)
        }
    })
    const result: Record<string, string[]> = {}
    highlightTree(tree, highlighter, (from, to, style) => {
        result[style] ??= []
        result[style].push(doc.slice(from, to))
    })
    return result
}

// The Box examples follow docs/docs/en/reference/match.rzk.md.
test('constructors in declarations and branch heads', () => {
    const tokens = highlights(`#data Box := box (value : Unit)
#def match-box (x :♯ Box) : ♯ Unit := match ♯ x (box a ⇒ mod ♯ a)`)
    assert.deepEqual(tokens.command, ['#data', '#def'])
    assert.deepEqual(tokens.constructors, ['box', 'box'])
    assert.deepEqual(tokens.modality, [':♯', '♯', '♯', '♯'])
    assert.deepEqual(tokens.operator, ['⇒'])
    assert.deepEqual(tokens.name, ['Box', 'value', 'match-box', 'x', 'Box', 'x', 'a', 'a'])
})

test('ASCII modalities and branch arrows', () => {
    const tokens = highlights(`#def f (x :_# Box) : _# Unit :=
  let mod _# b := x in match b into P (box a => mod _# a)`)
    assert.deepEqual(tokens.modality, [':_#', '_#', '_#', '_#'])
    assert.deepEqual(tokens.operator, ['=>'])
    assert.deepEqual(tokens.keyword, ['let', 'mod', 'in', 'match', 'into', 'mod'])
})

test('named holes, comments and strings', () => {
    const tokens = highlights(`#set-option "match" = "?ignored"
#compute (?goal, ?b, ?) -- ?ignored
{- #data X := x -}`)
    assert.deepEqual(tokens.hole, ['?goal', '?b', '?'])
    assert.deepEqual(tokens.comment, ['-- ?ignored', '{- #data X := x -}'])
    assert.deepEqual(tokens.string, ['"match"', '"?ignored"'])
})

test('cube and tope operators in both spellings', () => {
    const tokens = highlights(String.raw`#compute 0₂ ≤ 1₂ ∧ 0ᵢ ≡ 1ᵢ
#compute 0_2 <= 1_2 /\ 0_I === 1_I`)
    assert.deepEqual(tokens.operator, ['≤', '∧', '≡', '<=', '/\\', '==='])
    assert.deepEqual(tokens.builtin, ['0₂', '1₂', '0ᵢ', '1ᵢ', '0_2', '1_2', '0_I', '1_I'])
})
