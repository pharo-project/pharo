"
I check how a menu is built from the methods that have its pragma.
"
Class {
	#name : 'PragmaMenuBuilderTest',
	#superclass : 'TestCase',
	#instVars : [
		'builder'
	],
	#category : 'Morphic-Tests-Widgets',
	#package : 'Morphic-Tests',
	#tag : 'Widgets'
}

{ #category : 'examples' }
PragmaMenuBuilderTest class >> exampleMenuOn: aBuilder [

	<pragmaMenuBuilderTestMenu>
	(aBuilder item: #GrandChild) parent: #Child.
	(aBuilder item: #Child) parent: #Parent.
	aBuilder item: #Parent.
	(aBuilder item: #Orphan) parent: #Missing.
	(aBuilder item: #ChildOfTwin) parent: #Twin.
	(aBuilder item: #Twin) help: 'First'.
	(aBuilder item: #Twin) help: 'Second'
]

{ #category : 'running' }
PragmaMenuBuilderTest >> setUp [

	super setUp.
	builder := PragmaMenuBuilder pragmaKeyword: #pragmaMenuBuilderTestMenu model: nil.
	builder buildTree
]

{ #category : 'tests' }
PragmaMenuBuilderTest >> testFirstItemOfANameIsTheParent [

	self assert: (builder itemNamed: #ChildOfTwin) owner spec help equals: 'First'
]

{ #category : 'tests' }
PragmaMenuBuilderTest >> testItemWithAMissingParentStaysAtTheRoot [

	self assert: (builder itemNamed: #Orphan) owner identicalTo: builder
]

{ #category : 'tests' }
PragmaMenuBuilderTest >> testItemsAreMovedUnderTheirParent [
	"The parents are declared after their children"

	self assert: (builder itemNamed: #Child) owner name equals: #Parent.
	self assert: (builder itemNamed: #GrandChild) owner name equals: #Child
]
