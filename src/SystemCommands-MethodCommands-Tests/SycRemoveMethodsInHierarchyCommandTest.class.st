Class {
	#name : 'SycRemoveMethodsInHierarchyCommandTest',
	#superclass : 'TestCase',
	#instVars : [
		'classFactory',
		'shouldPreviewChanges'
	],
	#category : 'SystemCommands-MethodCommands-Tests-Tests',
	#package : 'SystemCommands-MethodCommands-Tests',
	#tag : 'Tests'
}

{ #category : 'running' }
SycRemoveMethodsInHierarchyCommandTest >> setUp [

	super setUp.
	classFactory := ClassFactoryForTestCase environment: self class environment.
	shouldPreviewChanges := ReRemoveMethodsInHierarchyDriver shouldPreviewChanges.
	ReRemoveMethodsInHierarchyDriver shouldPreviewChanges: false
]

{ #category : 'running' }
SycRemoveMethodsInHierarchyCommandTest >> tearDown [

	ReRemoveMethodsInHierarchyDriver shouldPreviewChanges: shouldPreviewChanges.
	classFactory cleanUp.
	super tearDown
]

{ #category : 'tests' }
SycRemoveMethodsInHierarchyCommandTest >> testExecuteRemovesTheMethodAndItsOverrides [
	"I do not write the selector as a symbol, because then this test would be found as a sender of the removed methods."

	| class subclass selector |
	selector := 'methodToRemoveInTheHierarchy' asSymbol.
	class := classFactory newClass.
	subclass := classFactory make: [ :aBuilder | aBuilder superclass: class ].
	{ class. subclass } do: [ :each | each compile: 'methodToRemoveInTheHierarchy ^ 1' ].

	(SycRemoveMethodsInHierarchyCommand for: { (class >> selector) }) execute.

	self deny: (class includesSelector: selector).
	self deny: (subclass includesSelector: selector)
]
