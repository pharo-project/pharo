"
I remember the items that the user selected by hand in a pane, for example a method in the method pane of the browser. When the pane shows another list, or when its list changes, I select them again, or select items of the same name. My methods ask the current selection of the pane (a `ClyDataSourceSelection`) to find these items and to select them.

## Selection rules

The examples use methods. `A>>x` is the method `x` of class A. Each selected item follows the rules on its own.

**How long I remember an item** depends on who selected it:

| Selected | I remember it |
| --- | --- |
| by the user, by hand | in every list, until the user selects others |
| by me, by its name | only while the pane shows the same list |

**When I select an item by its name** depends on what happens:

| What happens | By its name? | Why |
| --- | --- | --- |
| the user goes to another list | yes | the user can compare the `x` of several classes |
| the same list changes | no | the user did not ask for the new item |

**The pane shows another list**, for example because the user clicks another class. I look for the same item, and if it is not there, for one of the same name. Here the user selected `A>>x` by hand:

| The user clicks | Selected after |
| --- | --- |
| B, which has an `x` | `B>>x`, by its name |
| B, which has no `x` | nothing |
| then C, which has an `x` | `C>>x`, by its name |
| A again | `A>>x` |

**The list changes while the user looks at it**, for example because a method is added. What is selected stays selected until it is removed, and it is selected again if it comes back. A new item is not selected by its name. Here the user selected `A>>x` by hand, and then clicked B:

| Selected in B | What happens | Selected after |
| --- | --- | --- |
| `B>>x`, by its name | another method is added or removed | `B>>x` |
| `B>>x`, by its name | `B>>x` is removed | nothing |
| `B>>x`, by its name | `B>>x` is removed, then added again | `B>>x` |
| nothing, B has no `x` | `B>>x` is added | nothing |

But if the user selected an item by hand, I select it when it is added. Here the user selected `A>>x` by hand and clicked B. Then `A>>x` was removed:

| What happens | Selected after |
| --- | --- |
| the user clicks A again | nothing |
| then `A>>x` is added again | `A>>x` |

There is one exception: if I already selected another item of the same name, I keep it, because the user may be reading it. Here the user selected `A>>x` by hand. Then `A>>x` was removed, and the user selected the classes A and B together:

| What happens | The list shows | Selected after |
| --- | --- | --- |
| the pane shows the methods of A and B | `B>>x` | `B>>x`, by its name |
| `A>>x` is added again | `A>>x`, `B>>x` | `B>>x` |
| the user clicks A alone | `A>>x` | `A>>x` |

**The user shows or hides the inherited methods.** This is another list, so I also look for items of the same name. Here B is a subclass of A, and both have an `x`:

| Selected by hand | Selected in B | The user | Selected after |
| --- | --- | --- | --- |
| `A>>x` | `B>>x`, by its name | shows the inherited methods | `A>>x` |
| `A>>x` | `A>>x` | hides the inherited methods | `B>>x`, by its name |
| `B>>x` | `B>>x` | shows or hides the inherited methods | `B>>x` |

**Two selected items have the same name.** One item of the new list can replace both. Here the user selected the classes A and B together, then `A>>x` and `B>>x` by hand, and then clicked B alone:

| What happens | The list shows | Selected after |
| --- | --- | --- |
| the user selects A and B again | `A>>x`, `B>>x` | `A>>x` and `B>>x` |
| `A>>x` is removed, and then the user selects A and B again | `B>>x` | `B>>x`, which replaces both |
| then `A>>x` is added again | `A>>x`, `B>>x` | `B>>x` |

## Implementation notes

- `items` holds what the user selected by hand. It never loses an item, even when the list does not show it.
- `expectedObjects` holds what I look for when this list changes: the objects that I selected here for my items, and my items that have none here. It starts again with each new list.
- `isSameAsCurrent` tells whether the pane selects exactly my items. When they stay the same, nothing is announced.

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
	"I selected listedItems for the items of the user, often by their name: I remember them only while the pane shows this list.
	I also expect the items of the user that have none here, in case they are added to this list"

	| missingItems |
	missingItems := items reject: [ :myItem |
		listedItems anySatisfy: [ :listedItem | myItem isSimilarTo: listedItem ] ].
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
	"The user selected these items by hand: I remember them in every list, until the user selects others"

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
