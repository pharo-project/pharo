"
I am a dialog to select several items which does not open any window, so the tests need no world. I answer at once the items given with `selectedItems:`, as if the user selects them and accepts.
"
Class {
	#name : 'StSelectMultipleDialogMock',
	#superclass : 'SpSelectMultipleDialog',
	#category : 'Refactoring-UI-Tests',
	#package : 'Refactoring-UI-Tests'
}

{ #category : 'accessing' }
StSelectMultipleDialogMock >> openModal [

	^ self selectedItems
]
