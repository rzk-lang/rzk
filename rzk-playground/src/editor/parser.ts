import { parser } from 'rzk-lezer/src/parser'
import { styleTags, tags as t } from '@lezer/highlight'
import { LRLanguage } from '@codemirror/language'

const parserWithMetadata = parser.configure({
    props: [
        styleTags({
            LineComment: t.lineComment,
            BlockComment: t.blockComment,
            String: t.string,
            "#lang": t.moduleKeyword,
            "rzk-1": t.namespace,
            "#assume #check #compute-nf #compute-whnf #compute #data #def #define \
            #end #postulate #section #set-option #unset-option #variable #variables": t.definitionKeyword,
            "as uses let in match into mod eliminate compute with": t.keyword,
            "unit recBOT recOR refl refl_{ idJ $extract$ Projection Inversion": t.keyword,
            "Universe Cube Tope Unit": t.typeName,
            "Modality! ModalColon!": t.modifier,
            "LambdaStart Arrow! BranchArrow! Mapsto! Compose! Σ Sigma ∑ =_{ = |": t.operatorKeyword,
            "Comparison And! Or! CubeOperator sup inf": t.operatorKeyword,
            ": :=": t.definitionOperator,
            "} [ ]": t.brace,
            "( )": t.paren,
            ConstructorName: t.constant(t.variableName),
            HoleIdent: t.special(t.variableName),
            VarIdent: t.variableName
        })
    ]
})

export const language = LRLanguage.define({
    parser: parserWithMetadata
})
