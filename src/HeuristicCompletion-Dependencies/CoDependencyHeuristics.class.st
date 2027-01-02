"
I add to the code completion the heuristics that use the dependencies of a package. They propose the classes and the messages of the packages it depends on, before those of the rest of the system.

They need the dependency analyser of NewTools. This is why the completion works without them, and I add them when my package is loaded.
"
Class {
	#name : 'CoDependencyHeuristics',
	#superclass : 'Object',
	#category : 'HeuristicCompletion-Dependencies-Heuristics',
	#package : 'HeuristicCompletion-Dependencies',
	#tag : 'Heuristics'
}

{ #category : 'private' }
CoDependencyHeuristics class >> addMessagesHeuristicTo: heuristics [
	"The messages sent to self and super go first"

	heuristics
		add: CoDependencyMessageHeuristics new
		after: (heuristics detect: [ :each | each class = CoSuperMessageHeuristic ])
]

{ #category : 'private' }
CoDependencyHeuristics class >> addVariablesHeuristicTo: heuristics [
	"The classes of the dependencies go before all the other globals"

	heuristics
		add: (CoGlobalVariablesHeuristic new globalVariableFetcherClass: CoDependencyGlobalVariableFetcher)
		before: (heuristics detect: [ :each | each class = CoGlobalVariablesHeuristic ])
]

{ #category : 'class initialization' }
CoDependencyHeuristics class >> initialize [
	"Start from the default heuristics, to not add mine twice"

	CoASTHeuristicsResultSetBuilder
		initializeMessagesHeuristic;
		initializeVariablesHeuristic.
	self addMessagesHeuristicTo: CoASTHeuristicsResultSetBuilder messagesHeuristic.
	self addVariablesHeuristicTo: CoASTHeuristicsResultSetBuilder variablesHeuristic
]
