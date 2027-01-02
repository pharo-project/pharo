"
I check the selection rules of `ClyDesiredSelection` without a browser: a stub plays the current selection of the pane.

The names in my tests, for a user who selects the method `x` of class A and then clicks class B:

| In my tests | In the browser |
| --- | --- |
| `item` | `A>>x` |
| `itemOfSameName` | `B>>x` |
| `desiredSelection` | what the user selected by hand |
| `currentSelection` | what is selected in the pane now |

Each test tells a small story:

| Message | Meaning |
| --- | --- |
| `userSelected:` | the user selects these items by hand |
| `listShows:withSelected:` | what the list has, and what is selected in it, before the rules run |
| `restoreCurrentSelection:` | the pane shows another list: apply the rules |
| `restoreCurrentSelectionAfterUpdate:` | the same list changed: apply the rules |
| `currentSelection items` | what is selected after |
| `isChanged`, `isSilent` | whether the change was announced |
"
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
	"What the user sees before the selection is restored: the items of the list, and which ones are selected"

	currentSelection
		listedItems: shownItems;
		items: selectedItems
]

{ #category : 'running' }
ClyDesiredSelectionTest >> setUp [

	super setUp.
	item := ClyBrowserItem named: 'size' with: 'Array>>size'.
	itemOfSameName := ClyBrowserItem named: 'size' with: 'String>>size'.
	desiredSelection := ClyDesiredSelection new.
	currentSelection := ClyItemSelectionStub new
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsForgottenInTheNextList [
	"An item selected by its name is remembered only while the pane shows the same list"

	| isChanged |
	"The user selects item. The next list does not have it, so itemOfSameName is selected"
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	"The user goes to a third list, which is empty: nothing is selected"
	self listShows: #(  ) withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	"itemOfSameName is added to the third list. The user did not select it by hand, so it is not selected"
	self listShows: { itemOfSameName } withSelected: #(  ).
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection isEmpty.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsKeptWhenAnotherSelectedItemAppears [

	| otherItem isChanged |
	"The user selects item and otherItem. The next list has none of them, but it has itemOfSameName, which is selected"
	otherItem := ClyBrowserItem named: 'other' with: 'Symbol>>other'.
	self userSelected: { item. otherItem }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	"otherItem is added to the list. The user selected it by hand, so it is selected too"
	self listShows: { itemOfSameName. otherItem } withSelected: { itemOfSameName }.
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asSet equals: { itemOfSameName. otherItem } asSet.
	self assert: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsKeptWhenTheUsersItemAppears [
	"The selection does not change while the user is reading"

	| isChanged |
	"The user selects item. The next list does not have it, so itemOfSameName is selected"
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	"item is added to the list. The user still sees itemOfSameName selected"
	self listShows: { item. itemOfSameName } withSelected: { itemOfSameName }.
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asArray equals: { itemOfSameName }.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemSelectedByItsNameIsSelectedAgainWhenItReappears [

	| isChanged |
	"The user selects item. The next list does not have it, so itemOfSameName is selected"
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	"itemOfSameName is removed: nothing is selected"
	self listShows: #(  ) withSelected: #(  ).
	desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	"itemOfSameName is added again: the user sees it selected, as before"
	self listShows: { itemOfSameName } withSelected: #(  ).
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asArray equals: { itemOfSameName }.
	self deny: currentSelection isSilent.
	self assert: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemThatIsStillSelectedIsKeptSilently [

	| isChanged |
	"The user selected item, and this list has it"
	self userSelected: { item }.
	self listShows: { item } withSelected: { item }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	"item stays selected. Nothing changed for the user, so nothing is announced"
	self assert: currentSelection items equals: { item }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testItemThatReplacesTwoOfTheSameNameStaysTheOnlyOneSelected [
	"The user can select A>>x (item) and B>>x (itemOfSameName) together, when the pane shows the methods of both classes"

	| isChanged |
	self userSelected: { item. itemOfSameName }.

	"The next list has only B>>x: it is selected in place of both"
	self listShows: { itemOfSameName } withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.

	"A>>x is added again. The user still sees only B>>x selected"
	self listShows: { item. itemOfSameName } withSelected: { itemOfSameName }.
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asArray equals: { itemOfSameName }.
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
	"For example, the user selects a tag. In the next list, two open packages have a tag of this name: both are selected"

	| anotherOfSameName |
	anotherOfSameName := ClyBrowserItem named: 'size' with: 'Symbol>>size'.
	self userSelected: { item }.
	self listShows: { itemOfSameName. anotherOfSameName } withSelected: #(  ).

	desiredSelection restoreCurrentSelection: currentSelection.

	self assert: currentSelection items equals: { itemOfSameName. anotherOfSameName }
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testOneOfSeveralItemsIsSelectedAgainWhenItReappears [

	| isChanged |
	"The user selected two items. One was removed, and now it is added again"
	self userSelected: { item. itemOfSameName }.
	self listShows: { item. itemOfSameName } withSelected: { item }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	"Two items are selected now, not one: the change is announced"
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
	"An item is selected by its name only when the user goes to another list, for example by clicking another class.
	Here the user stays on the same list and did not ask for the new item, so it is not selected"

	| isChanged |
	"The user selected item, and it was removed. Now itemOfSameName is added to the same list"
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: #(  ).

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	"Nothing is selected, as before"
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

	| otherItem isChanged |
	"The user selected item and otherItem. This list does not have item, so itemOfSameName is selected with otherItem"
	otherItem := ClyBrowserItem named: 'other' with: 'Symbol>>other'.
	self userSelected: { item. otherItem }.
	self listShows: { itemOfSameName. otherItem } withSelected: { itemOfSameName. otherItem }.

	"The list changes, but it still has the two selected items"
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	"Both stay selected. Nothing changed for the user, so nothing is announced"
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
	"The user selected item. This list does not have it, so itemOfSameName is selected"
	self userSelected: { item }.
	self listShows: { itemOfSameName } withSelected: { itemOfSameName }.

	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	"itemOfSameName stays selected. Nothing changed for the user, so nothing is announced"
	self assert: currentSelection items equals: { itemOfSameName }.
	self assert: currentSelection isSilent.
	self deny: isChanged
]

{ #category : 'tests' }
ClyDesiredSelectionTest >> testUsersItemIsSelectedWhenItAppearsInTheNextList [

	| isChanged |
	"The user selects item. The next list is empty, so nothing is selected"
	self userSelected: { item }.
	self listShows: #(  ) withSelected: #(  ).
	desiredSelection restoreCurrentSelection: currentSelection.
	self assert: currentSelection isEmpty.

	"item is added to the list. The user selected it by hand, so it is selected"
	self listShows: { item } withSelected: #(  ).
	isChanged := desiredSelection restoreCurrentSelectionAfterUpdate: currentSelection.

	self assert: currentSelection items asArray equals: { item }.
	self assert: isChanged
]

{ #category : 'helpers' }
ClyDesiredSelectionTest >> userSelected: browserItems [
	"What the user selected by hand"

	desiredSelection items: browserItems
]
