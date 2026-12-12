"
I am what a pane remembers when there is no choice of the user to restore: the user has not selected anything yet, or the pane never restores its selection.

I am not the same as an empty `ClyDesiredSelection`, which means that the user chose to select nothing. After an update it would empty the current selection, while I leave it as it is.
"
Class {
	#name : 'ClyNoDesiredSelection',
	#superclass : 'ClyItemSelection',
	#category : 'Calypso-NavigationModel-Model',
	#package : 'Calypso-NavigationModel',
	#tag : 'Model'
}

{ #category : 'controlling' }
ClyNoDesiredSelection >> checkItemsOfCurrentSelection: currentSelection [
	"There is no choice to compare with"
]

{ #category : 'initialization' }
ClyNoDesiredSelection >> initialize [

	super initialize.
	items := #(  )
]

{ #category : 'controlling' }
ClyNoDesiredSelection >> restoreCurrentSelection: currentSelection [

	currentSelection beEmpty
]

{ #category : 'controlling' }
ClyNoDesiredSelection >> restoreCurrentSelectionAfterUpdate: currentSelection [

	^ false
]

{ #category : 'controlling' }
ClyNoDesiredSelection >> updateItemsWhichBelongsTo: aDataSource [

	^ false
]
