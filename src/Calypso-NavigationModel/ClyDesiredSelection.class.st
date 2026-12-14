"
I represent desired selection which should be restored on different data sources.
For example when in the browser user selects particular method and switches to another class then similar method (with same name) should be selected in new class automatically. 
I am created by ClyNavigationView when user manually selects new table items. When new data source is set to view I responsible to restore previous selection of table:
	desiredSelection restoreCurrentSelection: aDataSourceSelection 
Inside this method I ask given selection to find similar items as mine to set them as a new selection:
	aDataSourceSelection restoreDesiredSelectionWith: newItems silently: selectionIsSame.
Last argument indicates that items from new data source are same as selected before. So table should not trigger selection changed event because in fact selection is still same.
To achieve this logic I keep flag that I am the same as current selection from which I was created.
 
Internal Representation and Key Implementation Points.

    Instance Variables
	isSameAsCurrent:		<Boolean>
"
Class {
	#name : 'ClyDesiredSelection',
	#superclass : 'ClyItemSelection',
	#instVars : [
		'isSameAsCurrent',
		'expectedObjects'
	],
	#category : 'Calypso-NavigationModel-Model',
	#package : 'Calypso-NavigationModel',
	#tag : 'Model'
}

{ #category : 'controlling' }
ClyDesiredSelection >> checkItemsOfCurrentSelection: currentSelection [
	| newItems |
	isSameAsCurrent := false.
	newItems := currentSelection items.

	newItems size = items size ifFalse: [ ^self].
	newItems with: items do: [ :eachNewItem :eachMyItem |
		(eachNewItem isSameAs: eachMyItem) ifFalse: [ ^self ] ].

	isSameAsCurrent := true
]

{ #category : 'private' }
ClyDesiredSelection >> expectItemsLike: listedItems [
	"While the list stays the same, I look for the items that it shows for mine, and for mine that it does not show"

	| missingItems |
	missingItems := items asOrderedCollection.
	listedItems do: [ :listed |
		missingItems
			detect: [ :each | each isEqualTo: listed ]
			ifFound: [ :each | missingItems remove: each ]
			ifNone: [
				missingItems
					detect: [ :each | each isSimilarTo: listed ]
					ifFound: [ :each | missingItems remove: each ]
					ifNone: [ "In a tree, several items can have the name of one of mine" ] ] ].
	expectedObjects := listedItems , missingItems collect: [ :each | each actualObject ]
]

{ #category : 'initialization' }
ClyDesiredSelection >> initialize [
	super initialize.
	isSameAsCurrent := true
]

{ #category : 'testing' }
ClyDesiredSelection >> isSameAsCurrent [
	^ isSameAsCurrent
]

{ #category : 'accessing' }
ClyDesiredSelection >> isSameAsCurrent: anObject [
	isSameAsCurrent := anObject
]

{ #category : 'accessing' }
ClyDesiredSelection >> items: browserItems [

	super items: browserItems.
	expectedObjects := self actualObjects
]

{ #category : 'controlling' }
ClyDesiredSelection >> restoreCurrentSelection: currentSelection [
	"We should signal selection change only when previous selection was different
	and new given data source has no same items.
	We don't want trigger changes when selection was not changed in fact"
	| wasSameAsCurrent newItems currentSelectionIsChanged |
	wasSameAsCurrent := isSameAsCurrent.
	self checkItemsOfCurrentSelection: currentSelection.
	newItems := isSameAsCurrent
		ifTrue: [ currentSelection items]
		ifFalse: [ currentSelection findItemsSimilarTo: items].

	self expectItemsLike: newItems.
	currentSelectionIsChanged := (wasSameAsCurrent & isSameAsCurrent) not.
	currentSelection
		restoreDesiredSelectionWith: newItems
		silently: currentSelectionIsChanged not.
	^currentSelectionIsChanged
]

{ #category : 'controlling' }
ClyDesiredSelection >> restoreCurrentSelectionAfterUpdate: currentSelection [
	"We should signal selection change only when previous selection was different
	and new given data source has no same items.
	We don't want trigger changes when selection was not changed in fact
	DIFFERENCE from basic #restoreCurrentSelection::
	After update we should not switch selection to similar items.
	After update we should only try to restore exact selection as before.
	So we ask data source to find exactly the objects I expect in this list
	instead of something similar"
	| newItems |
	self checkItemsOfCurrentSelection: currentSelection.
	isSameAsCurrent ifTrue: [ ^false ].

	newItems := currentSelection findItemsWith: expectedObjects.
	"Everything I look for in this list is already selected, so there is nothing to restore: keep the current selection."
	(currentSelection includesAllItems: newItems) ifTrue: [ ^false ].

	currentSelection restoreDesiredSelectionWith: newItems silently: false.
	^true
]

{ #category : 'controlling' }
ClyDesiredSelection >> updateItemsWhichBelongsTo: aDataSource [
	"I work differently from the current selection, for two reasons:
	- desired selection should always keep all items even if some of them was removed from current data source
	- desired selection should never affect actual table selection ofter changes. That's why here we always return false which means that actual selection is not changed"
	| relatedItems updatedItems |
	relatedItems := items select: [ :each | each belongsToDataSource: aDataSource].
	updatedItems := aDataSource findBrowserItemsWith: (relatedItems collect: [:each | each actualObject]).
	relatedItems with: updatedItems do: [ :myItem :updatedBrowserItem |
		updatedBrowserItem ifNotNil: [ myItem updateItemWith: updatedBrowserItem ]].
	^false
]
