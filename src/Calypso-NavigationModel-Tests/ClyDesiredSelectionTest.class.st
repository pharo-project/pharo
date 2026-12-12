Class {
	#name : 'ClyDesiredSelectionTest',
	#superclass : 'TestCase',
	#instVars : [
		'desiredSelection',
		'currentSelection',
		'item',
		'itemOfSameName'
	],
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'running' }
ClyDesiredSelectionTest >> setUp [

	super setUp.
	item := ClyBrowserItem named: 'size' with: Array.
	itemOfSameName := ClyBrowserItem named: 'size' with: String.
	desiredSelection := ClyDesiredSelection new items: { item }.
	currentSelection := ClyItemSelectionStub new items: #(  )
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemThatIsStillSelectedIsKeptSilently [

	currentSelection items: { item }.

	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }.
	self assert: currentSelection isSilent
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testNewItemsSelectTheOneOfTheSameName [

	currentSelection listedItems: { itemOfSameName }.

	desiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName }.
	self deny: currentSelection isSilent
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateDoesNotSelectAnItemOfTheSameName [

	currentSelection listedItems: { itemOfSameName }.

	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection isEmpty.
	self deny: currentSelection isSilent
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateSelectsTheSameItemAgain [

	currentSelection listedItems: { itemOfSameName. item }.

	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }
]
