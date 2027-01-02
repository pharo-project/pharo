"
I hold the tests of `AST-Core` and those of `ParseTreeRewriter`.

Other test packages use my helpers:
- `OCCodeSnippet` is a collection of small pieces of code, correct or faulty, with what the tools must answer for each. `OCCodeSnippetTest` is subclassed to run a test on all of them, as `General-Rules-Tests` and `Shout-Tests` do.
- `OCParseTreeTest` is a superclass for the tests on syntax trees, such as those of `Refactoring-CompilerSupport-Tests`.
- `OCMockRequestor` records what the compiler tells its requestor.
"
Class {
	#name : 'ManifestASTCoreTests',
	#superclass : 'PackageManifest',
	#category : 'AST-Core-Tests-Manifest',
	#package : 'AST-Core-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestASTCoreTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Collections-Abstract')
]

{ #category : 'code-critics' }
ManifestASTCoreTests class >> ruleGRTemporaryNeitherReadNorWrittenRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#OCEvaluationTest #testEvaluateForContext #false)) #'2019-07-05T11:16:20.959329+02:00') )
]
