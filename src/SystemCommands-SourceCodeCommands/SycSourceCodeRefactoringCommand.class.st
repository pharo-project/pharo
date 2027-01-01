Class {
	#name : 'SycSourceCodeRefactoringCommand',
	#superclass : 'SycSourceCodeCommand',
	#traits : 'TRefactoringCommandSupport',
	#classTraits : 'TRefactoringCommandSupport classTrait',
	#instVars : [
		'refactoringScopes'
	],
	#category : 'SystemCommands-SourceCodeCommands',
	#package : 'SystemCommands-SourceCodeCommands'
}

{ #category : 'converting' }
SycSourceCodeRefactoringCommand >> asRefactorings [
	self subclassResponsibility
]

{ #category : 'execution' }
SycSourceCodeRefactoringCommand >> executeRefactoring [

	^ self executeRefactoring: self asRefactorings
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> executeRefactoring: refactoring [

	[ refactoring first execute ]
		on: RBRefactoringError
		do: [ :e | self morphicUIManager alert: e messageText ]
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> mapInterval: anInterval from: displayedText to: sourceText [
	"Map a selection interval from displayedText (for example when format-as-you-read
	is enabled) to the corresponding interval in sourceText by matching syntax nodes.
	Refuse uncertain matches by answering an empty interval."

	| displayedAST sourceAST displayedNodes sourceNodes selectedNode mappedNode nodeStart nodeStop |
	displayedAST := OCParser parseMethod: displayedText onError: [ ^ 1 to: 0 ].
	sourceAST := OCParser parseMethod: sourceText onError: [ ^ 1 to: 0 ].
	displayedAST = sourceAST ifFalse: [ ^ 1 to: 0 ].

	displayedNodes := displayedAST allChildren.
	sourceNodes := sourceAST allChildren.
	displayedNodes size = sourceNodes size ifFalse: [ ^ 1 to: 0 ].

	selectedNode := displayedAST bestNodeFor: anInterval.
	selectedNode ifNil: [ ^ 1 to: 0 ].

	selectedNode isSequence ifTrue: [
		^ self
			mapSequenceNode: selectedNode
			interval: anInterval
			displayedNodes: displayedNodes
			sourceNodes: sourceNodes ].

	nodeStart := selectedNode isValue
		ifTrue: [ selectedNode startWithoutParentheses ]
		ifFalse: [ selectedNode start ].
	nodeStop := selectedNode isValue
		ifTrue: [ selectedNode stopWithoutParentheses ]
		ifFalse: [ selectedNode stop ].
	(anInterval first <= nodeStart and: [ anInterval last >= nodeStop ])
		ifFalse: [ ^ 1 to: 0 ].
	mappedNode := self mapNode: selectedNode from: displayedNodes to: sourceNodes.
	mappedNode ifNil: [ ^ 1 to: 0 ].
	^ (selectedNode isValue and: [
		anInterval first > selectedNode start or: [ anInterval last < selectedNode stop ] ])
		ifTrue: [ mappedNode startWithoutParentheses to: mappedNode stopWithoutParentheses ]
		ifFalse: [ mappedNode sourceInterval ]
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> mapNode: aNode from: displayedNodes to: sourceNodes [

	| index candidate |
	index := displayedNodes identityIndexOf: aNode ifAbsent: [ ^ nil ].
	candidate := sourceNodes at: index.
	candidate = aNode ifFalse: [ ^ nil ].
	^ candidate
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> mapSequenceNode: aSequenceNode interval: anInterval displayedNodes: displayedNodes sourceNodes: sourceNodes [

	| selectedStatements firstMapped lastMapped includesTemporaries |
	includesTemporaries := aSequenceNode leftBar isNotNil
		and: [ anInterval first <= aSequenceNode leftBar ].
	selectedStatements := aSequenceNode statements select: [ :stmt |
		stmt stop >= anInterval first and: [ stmt start <= anInterval last ] ].
	selectedStatements isEmpty ifTrue: [ ^ 1 to: 0 ].

	includesTemporaries ifFalse: [
		(anInterval first <= selectedStatements first start
			and: [ anInterval last >= selectedStatements last stop ])
			ifFalse: [ ^ 1 to: 0 ].
		firstMapped := self mapNode: selectedStatements first from: displayedNodes to: sourceNodes.
		lastMapped := self mapNode: selectedStatements last from: displayedNodes to: sourceNodes.
		(firstMapped isNil or: [ lastMapped isNil ]) ifTrue: [ ^ 1 to: 0 ].
		^ firstMapped start to: lastMapped stop ].

	(anInterval first <= aSequenceNode start and: [ anInterval last >= aSequenceNode stop ])
		ifFalse: [ ^ 1 to: 0 ].
	^ (self mapNode: aSequenceNode from: displayedNodes to: sourceNodes)
		ifNil: [ 1 to: 0 ]
		ifNotNil: [ :mapped | mapped sourceInterval ]
]

{ #category : 'execution' }
SycSourceCodeRefactoringCommand >> prepareFullExecution [

	refactoringScopes := self context refactoringScopes
]

{ #category : 'private' }
SycSourceCodeRefactoringCommand >> sourceIntervalFor: anInterval [
	"Translate a selection interval from the editor's displayed text into the compiled
	method's sourceCode when format-as-you-read alters formatting."

	| ctx displayedText sourceText |
	anInterval isEmpty ifTrue: [ ^ anInterval ].
	ctx := self context.
	(ctx isNil or: [ ctx hasUnacceptedEdits ]) ifTrue: [ ^ anInterval ].
	self method ifNil: [ ^ anInterval ].
	displayedText := ctx editor pendingText asString.
	sourceText := self method sourceCode.
	displayedText = sourceText ifTrue: [ ^ anInterval ].
	^ self mapInterval: anInterval from: displayedText to: sourceText
]
