Class {
	#name : 'ClySortBrowserItemFunctionTest',
	#superclass : 'ClySortFunctionTest',
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'tests' }
ClySortBrowserItemFunctionTest >> testCompareTwoItems [

	| itemA itemB |
	function := ClySortBrowserItemFunction with: ClySortByNameFunction ascending.
	itemA := (ClyExampleItem named: 'A') asCalypsoBrowserItem.
	itemB := (ClyExampleItem named: 'B') asCalypsoBrowserItem.

	self deny: (function value: itemB value: itemA).
	self assert: (function value: itemA value: itemB).
	self assert: (function value: itemB value: itemB)
]

{ #category : 'tests' }
ClySortBrowserItemFunctionTest >> testComparisonWithAnotherFunction [
	| function2 |
	function := ClySortBrowserItemFunction with: ClySortByNameFunction ascending.
	function2 := ClySortBrowserItemFunction with: ClySortByNameFunction ascending.

	self assert: function equals: function2.
	self assert: function hash equals: function2 hash.

	function2 := ClySortBrowserItemFunction with: ClySortByNameFunction descending.
	self deny: function equals: function2
]
