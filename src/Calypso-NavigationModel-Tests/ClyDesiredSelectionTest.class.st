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
ClyDesiredSelectionTest >> testLosingOneOfSeveralItemsIsNotSilent [

	| otherItem |
	otherItem := ClyBrowserItem named: 'other' with: Symbol.
	desiredSelection items: { item. itemOfSameName }.
	currentSelection
		listedItems: { item. otherItem };
		items: { item. otherItem }.

	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }.
	self deny: currentSelection isSilent
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testNewItemsSelectNothingWhenTheUserSelectedNothing [

	desiredSelection items: #(  ).
	currentSelection
		listedItems: { item };
		items: { item }.

	desiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection isEmpty
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testNewItemsSelectTheOneOfTheSameName [

	currentSelection listedItems: { itemOfSameName }.

	desiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName }.
	self deny: currentSelection isSilent
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testSeveralItemsThatAreStillSelectedAreKeptSilently [

	desiredSelection items: { item. itemOfSameName }.
	currentSelection
		listedItems: { item. itemOfSameName };
		items: { item. itemOfSameName }.

	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item. itemOfSameName }.
	self assert: currentSelection isSilent
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateDoesNotSelectAnItemOfTheSameName [

	currentSelection listedItems: { itemOfSameName }.

	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection isEmpty
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateKeepsTheCurrentSelectionWhenTheUserSelectedNothing [

	| isChanged |
	desiredSelection items: #(  ).
	currentSelection
		listedItems: { item };
		items: { item }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateSelectsTheSameItemAgain [

	currentSelection listedItems: { itemOfSameName. item }.

	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateWithoutTheDesiredItemKeepsTheCurrentSelection [

	| isChanged |
	currentSelection
		listedItems: { itemOfSameName };
		items: { itemOfSameName }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName }.
	self deny: isChanged
]
