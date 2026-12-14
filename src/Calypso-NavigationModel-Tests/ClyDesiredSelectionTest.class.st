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

{ #category : 'helpers' }
ClyDesiredSelectionTest >> listShows: shownItems withSelected: selectedItems [
	"What the list shows just before the update, and which of these items are already selected"

	currentSelection
		listedItems: shownItems;
		items: selectedItems
]

{ #category : 'running' }
ClyDesiredSelectionTest >> setUp [

	super setUp.
	item := ClyBrowserItem named: 'size' with: Array.
	itemOfSameName := ClyBrowserItem named: 'size' with: String.
	desiredSelection := ClyDesiredSelection new.
	currentSelection := ClyItemSelectionStub new
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsForgottenInTheNextList [

	| isChanged |
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.
	self listShows: #(  ) withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	self listShows: { itemOfSameName } withSelected: #(  ).
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection isEmpty.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsKeptWhenAnotherSelectedItemAppears [

	| otherItem isChanged |
	otherItem := ClyBrowserItem named: 'other' with: Symbol.
	self userSelected: { item. otherItem }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	self listShows: { itemOfSameName. otherItem } withSelected: { itemOfSameName }.
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asSet equals: { itemOfSameName. otherItem } asSet.
	self assert: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsKeptWhenTheUsersItemAppears [

	| isChanged |
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	self listShows: { item. itemOfSameName } withSelected: { itemOfSameName }.
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asArray equals: { itemOfSameName }.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsSelectedAgainWhenItReappears [

	| isChanged |
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.
	self listShows: #(  ) withSelected: #(  ).
	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self listShows: { itemOfSameName } withSelected: #(  ).
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asArray equals: { itemOfSameName }.
	self deny: currentSelection isSilent.
	self assert: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemThatIsStillSelectedIsKeptSilently [

	| isChanged |
	self userSelected: { item }.
	self listShows: { item } withSelected: { item }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testLosingOneOfSeveralItemsKeepsTheOthers [

	| isChanged |
	self userSelected: { item. itemOfSameName }.
	self listShows: { item } withSelected: { item }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testMissingItemIsSelectedWhenItAppearsNextToOneOfTheSameName [
	"The user selected two items of the same name, and the new list shows only one of them"

	| isChanged |
	self userSelected: { item. itemOfSameName }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	self listShows: { item. itemOfSameName } withSelected: { itemOfSameName }.
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asSet equals: { item. itemOfSameName } asSet.
	self assert: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testNewItemsSelectNothingWhenTheUserSelectedNothing [

	self userSelected: #(  ).
	self listShows: { item } withSelected: { item }.

	desiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection isEmpty
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testNewItemsSelectTheOneOfTheSameName [

	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).

	desiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName }.
	self deny: currentSelection isSilent
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testNewItemsSelectTheOnesOfTheSameNameInATree [
	"For example, two open packages can each have a tag of the same name"

	| anotherOfSameName |
	anotherOfSameName := ClyBrowserItem named: 'size' with: Symbol.
	self userSelected: { item }.
	self listShows: { itemOfSameName. anotherOfSameName } withSelected: #(  ).

	desiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName. anotherOfSameName }
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testOneOfSeveralItemsIsSelectedAgainWhenItReappears [

	| isChanged |
	self userSelected: { item. itemOfSameName }.
	self listShows: { item. itemOfSameName } withSelected: { item }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item. itemOfSameName }.
	self deny: currentSelection isSilent.
	self assert: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testSeveralItemsThatAreStillSelectedAreKeptSilently [

	| isChanged |
	self userSelected: { item. itemOfSameName }.
	self listShows: { item. itemOfSameName } withSelected: { item. itemOfSameName }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item. itemOfSameName }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateDoesNotSelectAnItemOfTheSameName [

	| isChanged |
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection isEmpty.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateKeepsTheCurrentSelectionWhenTheUserSelectedNothing [

	| isChanged |
	self userSelected: #(  ).
	self listShows: { item } withSelected: { item }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateKeepsTheItemSelectedByItsNameWithAnother [
	"The list has no item, so itemOfSameName was selected instead, by its name"

	| otherItem isChanged |
	otherItem := ClyBrowserItem named: 'other' with: Symbol.
	self userSelected: { item. otherItem }.
	self listShows: { itemOfSameName. otherItem } withSelected: { itemOfSameName. otherItem }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName. otherItem }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateSelectsTheSameItemAgain [

	| isChanged |
	self userSelected: { item }.
	self listShows: { itemOfSameName. item } withSelected: #(  ).

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { item }.
	self deny: currentSelection isSilent.
	self assert: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUpdateWithoutTheDesiredItemKeepsTheCurrentSelection [

	| isChanged |
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: { itemOfSameName }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'helpers' }
ClyDesiredSelectionTest >> userSelected: browserItems [
	"What the user selected by hand, before the list changed"

	desiredSelection items: browserItems
]
