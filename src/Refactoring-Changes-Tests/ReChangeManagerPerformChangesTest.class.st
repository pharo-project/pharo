Class {
	#name : 'ReChangeManagerPerformChangesTest',
	#superclass : 'TestCase',
	#instVars : [
		'manager'
	],
	#category : 'Refactoring-Changes-Tests',
	#package : 'Refactoring-Changes-Tests'
}

{ #category : 'instance creation' }
ReChangeManagerPerformChangesTest >> listOfMockChangesWithSize: aNumber [

	^ (1 to: aNumber) collect: [ :i | ReChangeMock new name: i asString ]
]

{ #category : 'instance creation' }
ReChangeManagerPerformChangesTest >> newMockChange [

	^ ReChangeMock new
]

{ #category : 'running' }
ReChangeManagerPerformChangesTest >> setUp [

	super setUp.
	ReChangeManager nuke.
	manager := ReChangeManager instance
]

{ #category : 'tests' }
ReChangeManagerPerformChangesTest >> testPerformChanges [

	| changes |
	changes := self listOfMockChangesWithSize: 5.
	manager performChanges: changes.
	
	manager undoLastRefactoring.
	
	self deny: manager hasUndoableOperations
]

{ #category : 'tests' }
ReChangeManagerPerformChangesTest >> testPerformChangesWhenChangesBiggerThanUndoSizeExpectCorrectChangesUndone [

	| changes undoneChanges |
	changes := self listOfMockChangesWithSize: manager class undoSize + 1.
	manager performChanges: changes.
	
	undoneChanges := manager undoLastRefactoring.
	
	self assertCollection: undoneChanges first changes asArray equals: changes reversed asArray
]

{ #category : 'tests' }
ReChangeManagerPerformChangesTest >> testPerformChangesWhenChangesSmallerThanUndoSizeExpectCorrectChangesUndone [

	| changes undoneChanges |
	changes := self listOfMockChangesWithSize: 5.
	manager performChanges: changes.
	
	undoneChanges := manager undoLastRefactoring.
	
	self assertCollection: undoneChanges first changes asArray equals: changes reversed asArray
]

{ #category : 'tests' }
ReChangeManagerPerformChangesTest >> testUndoLastRefactoringUndoesOnlyOneRefactoringAtATime [

	| first second third undone3 undone2 undone1 |
	first := self listOfMockChangesWithSize: 2.
	second := self listOfMockChangesWithSize: 3.
	third := self listOfMockChangesWithSize: 1.

	manager performChanges: first.
	manager performChanges: second.
	manager performChanges: third.

	undone3 := manager undoLastRefactoring.
	self assert: undone3 size equals: 1.
	self assertCollection: undone3 first changes asArray equals: third reversed asArray.
	self assert: manager hasUndoableOperations.

	undone2 := manager undoLastRefactoring.
	self assert: undone2 size equals: 1.
	self assertCollection: undone2 first changes asArray equals: second reversed asArray.
	self assert: manager hasUndoableOperations.

	undone1 := manager undoLastRefactoring.
	self assert: undone1 size equals: 1.
	self assertCollection: undone1 first changes asArray equals: first reversed asArray.
	self deny: manager hasUndoableOperations.
	self assert: manager hasRedoableOperations
]

{ #category : 'tests' }
ReChangeManagerPerformChangesTest >> testUndoLastRefactoringWithRealCodeChangesPreservesEarlierUndoHistory [

	| factory addOne addTwo |
	factory := ReChangeManager changeFactory.
	addOne := factory
		addMethodSource: 'tempUndoRedoTestOne ^ 10'
		in: ReChangeMock
		classified: #testing.
	addTwo := factory
		addMethodSource: 'tempUndoRedoTestTwo ^ 20'
		in: ReChangeMock
		classified: #testing.
	[
		manager performChanges: { addOne }.
		manager performChanges: { addTwo }.
		self assert: (ReChangeMock canUnderstand: #tempUndoRedoTestOne).
		self assert: (ReChangeMock canUnderstand: #tempUndoRedoTestTwo).

		manager undoLastRefactoring.
		self deny: (ReChangeMock canUnderstand: #tempUndoRedoTestTwo).
		self assert: (ReChangeMock canUnderstand: #tempUndoRedoTestOne).
		self assert: manager hasUndoableOperations.
		self assert: manager hasRedoableOperations.

		manager undoLastRefactoring.
		self deny: (ReChangeMock canUnderstand: #tempUndoRedoTestOne).
		self deny: manager hasUndoableOperations.

		manager redoOperation.
		self assert: (ReChangeMock canUnderstand: #tempUndoRedoTestOne).
		self deny: (ReChangeMock canUnderstand: #tempUndoRedoTestTwo).

		manager redoOperation.
		self assert: (ReChangeMock canUnderstand: #tempUndoRedoTestTwo).

		manager undoLastRefactoring.
		manager undoLastRefactoring.
		self deny: (ReChangeMock canUnderstand: #tempUndoRedoTestOne).
		self deny: (ReChangeMock canUnderstand: #tempUndoRedoTestTwo)
	] ensure: [
		manager ignoreChangesWhile: [
			(ReChangeMock includesSelector: #tempUndoRedoTestOne)
				ifTrue: [ ReChangeMock removeSelector: #tempUndoRedoTestOne ].
			(ReChangeMock includesSelector: #tempUndoRedoTestTwo)
				ifTrue: [ ReChangeMock removeSelector: #tempUndoRedoTestTwo ] ] ]
]

{ #category : 'tests' }
ReChangeManagerPerformChangesTest >> testUndoPointersStayBoundedByUndoSize [

	| limit |
	limit := manager class undoSize.
	1 to: limit + 5 do: [ :i |
		manager performChanges: { (self newMockChange name: i asString; yourself) } ].

	limit timesRepeat: [
		self assert: manager hasUndoableOperations.
		manager undoLastRefactoring ].
	self deny: manager hasUndoableOperations.
	self assertEmpty: manager undoPointers
]
