Class {
	#name : 'ClyNoDesiredSelectionTest',
	#superclass : 'TestCase',
	#instVars : [
		'noDesiredSelection',
		'currentSelection',
		'item'
	],
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'running' }
ClyNoDesiredSelectionTest >> setUp [

	super setUp.
	item := ClyBrowserItem named: 'size' with: Array.
	noDesiredSelection := ClyNoDesiredSelection new.
	currentSelection := ClyItemSelectionStub new items: { item }
]

{ #category : 'tests' }
ClyNoDesiredSelectionTest >> testIsEmpty [

	self assert: noDesiredSelection isEmpty
]

{ #category : 'tests' }
ClyNoDesiredSelectionTest >> testNewItemsSelectNothing [

	noDesiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection isEmpty
]

{ #category : 'tests' }
ClyNoDesiredSelectionTest >> testUpdateKeepsTheCurrentSelection [

	| isChanged |
	isChanged := noDesiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self deny: isChanged.
	self assert: currentSelection items equals: { item }
]
