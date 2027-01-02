Class {
	#name : 'CoDependencyHeuristicsTest',
	#superclass : 'CoMiniTestCase',
	#instVars : [
		'messages',
		'variables'
	],
	#category : 'HeuristicCompletion-Dependencies-Tests',
	#package : 'HeuristicCompletion-Dependencies-Tests'
}

{ #category : 'running' }
CoDependencyHeuristicsTest >> setUp [

	super setUp.
	messages := CoASTHeuristicsResultSetBuilder messagesHeuristic.
	variables := CoASTHeuristicsResultSetBuilder variablesHeuristic
]

{ #category : 'running' }
CoDependencyHeuristicsTest >> tearDown [

	CoASTHeuristicsResultSetBuilder
		messagesHeuristic: messages;
		variablesHeuristic: variables.
	super tearDown
]

{ #category : 'tests' }
CoDependencyHeuristicsTest >> testClassesOfTheDependenciesGoBeforeTheOtherGlobals [

	| fetchers |
	CoDependencyHeuristics initialize.
	fetchers := CoASTHeuristicsResultSetBuilder variablesHeuristic
		            select: [ :each | each class = CoGlobalVariablesHeuristic ]
		            thenCollect: [ :each | each globalVariableFetcherClass ].
	self assert: fetchers asArray equals: {
			CoDependencyGlobalVariableFetcher.
			CoGlobalVariableFetcher }
]

{ #category : 'tests' }
CoDependencyHeuristicsTest >> testInitializeTwiceAddsTheHeuristicsOnce [

	| numberOfMessages numberOfVariables |
	CoDependencyHeuristics initialize.
	numberOfMessages := CoASTHeuristicsResultSetBuilder messagesHeuristic size.
	numberOfVariables := CoASTHeuristicsResultSetBuilder variablesHeuristic size.
	CoDependencyHeuristics initialize.
	self assert: CoASTHeuristicsResultSetBuilder messagesHeuristic size equals: numberOfMessages.
	self assert: CoASTHeuristicsResultSetBuilder variablesHeuristic size equals: numberOfVariables
]

{ #category : 'tests' }
CoDependencyHeuristicsTest >> testMessagesOfTheDependenciesGoAfterSelfAndSuper [

	CoDependencyHeuristics initialize.
	self
		assert: ((CoASTHeuristicsResultSetBuilder messagesHeuristic first: 3) collect: [ :each | each class ]) asArray
		equals: {
				CoSelfMessageHeuristic.
				CoSuperMessageHeuristic.
				CoDependencyMessageHeuristics }
]
