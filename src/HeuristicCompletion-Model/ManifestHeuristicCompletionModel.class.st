"
I compute the completions proposed while a user types code. From the syntax tree and the position of the cursor, I choose where to look for names, and give them one by one, so that the whole system is not scanned to show the first proposals.

## Entry points

- `CoCompletionContext` is what an editor asks: it receives the source and the position, and answers the entries.
- `CoASTHeuristicsResultSetBuilder` chooses the heuristics to apply, according to the node at the cursor.
- `CoASTNodeFetcherHeuristic` is the superclass of the heuristics. Each one handles a kind of node or gives it to the next one.
- `CoFetcher` is the superclass of the fetchers, which give the entries one at a time. Fetchers can be put in sequence, filtered and decorated.
- `CoBinnedResultSet` groups the entries by kind of match: beginning with the text, close to it (typing mistakes), or abbreviated by it.

## Interactions with other packages

*Depends on*:
- `AST-Core`, for the syntax tree.
- `NECompletion`, for the entries, and `NECompletion-Preferences`, for the settings.
- `NewTools-DependencyAnalyser`, to propose first the names of the package and of its dependencies.

*Used by*: `HeuristicCompletion-Morphic`, which plugs me in the text editors, `Spec2-Code-Morphic` and the packages `NewTools-Spotter-*`.

## Extension points

- Add or replace heuristics: `CoASTHeuristicsResultSetBuilder class` keeps their lists in `messagesHeuristic`, `variablesHeuristic`, `methodNodesHeuristic` and `symbolsHeuristic`.
- Subclass `CoASTResultSetBuilder` and define the `visit*` messages, to decide everything from the syntax tree. Each must answer a `CoBinnedResultSet`.
- Subclass `CoResultSetBuilder` and define `buildCompletion`, to complete without a syntax tree.

`CoCompletionEngine`, of `HeuristicCompletion-Morphic`, takes the builder to use:

```smalltalk
CoCompletionEngine new
	completionBuilder: CoASTHeuristicsResultSetBuilder new;
	yourself
```
"
Class {
	#name : 'ManifestHeuristicCompletionModel',
	#superclass : 'PackageManifest',
	#category : 'HeuristicCompletion-Model-Manifest',
	#package : 'HeuristicCompletion-Model',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestHeuristicCompletionModel class >> ruleReSendsDifferentSuperRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'CoSystemEnvironment class' #forSmalltalkGlobals #true)) #'2020-03-26T14:29:31.095031+01:00') )
]

{ #category : 'code-critics' }
ManifestHeuristicCompletionModel class >> ruleReTempsReadBeforeWrittenRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#CoFetcher #next: #false)) #'2020-03-26T14:50:53.739628+01:00') #(#(#RGMethodDefinition #(#CoTypeInferencer #visitCascadeNode: #false)) #'2020-03-26T14:50:59.173856+01:00') )
]

{ #category : 'code-critics' }
ManifestHeuristicCompletionModel class >> ruleReUsesTrueRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#CoTypeInferencer #visitMessageNode:receiverType: #false)) #'2020-03-26T14:21:20.676631+01:00') )
]
