"
I hold the syntax tree of Pharo code: the scanner and the parser that build it from source text, its nodes, and the visitors that walk through it.
I also search code with patterns, where a name can match any expression. The names of my classes start with `OC`, although their old comments still say `AST` or `RB`.

## Entry points

- `OCParser` parses an expression or a method. `parseFaultyExpression:` and `parseFaultyMethod:` accept wrong code: its wrong parts become instances of `OCParseErrorNode`.
- `OCProgramNodeVisitor` is the root of the visitors.
- `OCParseTreeSearcher` finds the nodes that match a pattern.
- `ast`, sent to a method, answers its tree from `OCASTCache`. Do not modify that tree: ask `parseTree` for a new one.

```smalltalk
OCParser parseExpression: '1 + 2'
```

## Interactions with other packages

*Used by*: `OpalCompiler-Core` to compile, `ParseTreeRewriter`, `Refactoring-Core`, `Reflectivity`, `Flashback-Decompiler`, `ClassParser` and `Shout`.

*Must not depend on*: any package outside the bootstrap. The rule `PharoBootstrapRule` of `Specific-Rules` checks it.

## Extension points

- `OCAbstractFormatter` is subclassed to add a formatter. I only have a simple one, `OCSimpleFormatter`: the one of the tools is in `EnlumineurFormatter`. A package chooses its formatter by redefining `formatter` in its manifest.
- `OCASTCacheMissStrategy` says how a tree missing from the cache is built. `Reflectivity` replaces it with its own strategy.
"
Class {
	#name : 'ManifestASTCore',
	#superclass : 'PackageManifest',
	#category : 'AST-Core-Manifest',
	#package : 'AST-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestASTCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #( #'System-Time')
]

{ #category : 'meta data' }
ManifestASTCore class >> rejectRules [
^ #('LawOfDemeterRule')
]

{ #category : 'meta data' }
ManifestASTCore class >> ruleEquivalentSuperclassMethodsRuleV1FalsePositive [
^ #(#(#(#RGMethodDefinition #(#OCProgramNode #isBlock #false)) #'2013-03-29T18:06:26.929+01:00') )
]

{ #category : 'meta data' }
ManifestASTCore class >> ruleLongMethodsRuleV1FalsePositive [
^ #(#(#(#RGMethodDefinition #(#OCParser #parseBlockArgsInto: #false)) #'2013-03-29T18:06:27.028000001+01:00') #(#(#RGMethodDefinition #(#OCParser #patchLiteralArrayToken #false)) #'2013-03-29T18:06:27.030000002+01:00') #(#(#RGMethodDefinition #(#RBConfigurableFormatter #needsParenthesisFor: #false)) #'2013-03-29T18:06:27.030000009+01:00') #(#(#RGMethodDefinition #(#OCParser #parsePrimitiveObject #false)) #'2013-03-29T18:06:27.028000002+01:00') #(#(#RGMethodDefinition #(#RBFormatter #needsParenthesisFor: #false)) #'2013-03-29T18:06:27.028+01:00') #(#(#RGMethodDefinition #(#RBFormatter #formatMessage:cascade: #false)) #'2013-03-29T18:06:27.03+01:00') #(#(#RGMethodDefinition #(#'RBConfigurableFormatter class' #initialize #true)) #'2013-03-29T18:06:27.030000001+01:00') #(#(#RGMethodDefinition #(#OCParseTreeRewriter #visitCascadeNode: #false)) #'2013-03-29T18:06:27.030000004+01:00') #(#(#RGMethodDefinition #(#'RBConfigurableFormatter class' #settingsOn: #true)) #'2013-03-29T18:06:27.030000006+01:00') #(#(#RGMethodDefinition #(#OCProgramNode #matchList:index:against:index:inContext: #false)) #'2013-03-29T18:06:27.030000008+01:00') #(#(#RGMethodDefinition #(#OCMessageNode #replaceSourceWithMessageNode: #false)) #'2013-03-29T18:06:27.030000003+01:00') #(#(#RGMethodDefinition #(#OCParser #parseCascadeMessage #false)) #'2013-03-29T18:06:27.030000007+01:00') )
]

{ #category : 'code-critics' }
ManifestASTCore class >> ruleReCompactSourceCodeRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#OCProgramNode #statementCharacter #false)) #'2023-01-02T00:23:08.164937+01:00') )
]

{ #category : 'meta data' }
ManifestASTCore class >> ruleRefersToClassRuleV1FalsePositive [
^ #(#(#(#RGMethodDefinition #(#'ASTLiteralNode class' #literalToken: #true)) #'2013-03-29T18:06:27.069+01:00') )
]

{ #category : 'meta data' }
ManifestASTCore class >> ruleSendsDifferentSuperRuleV1TODO [
^ #(#(#(#RGMethodDefinition #(#OCMessageNode #replaceSourceWithMessageNode: #false)) #'2013-03-29T18:06:27.369+01:00') )
]
