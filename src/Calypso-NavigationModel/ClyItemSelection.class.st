"
I represent the items that are selected in a list, for example the methods selected in the method pane of the browser. I answer questions about them, such as the objects they show (`actualObjects`) or which one was selected last (`lastSelectedItem`).

I know nothing about the widget that shows the list: my subclasses do.
"
Class {
	#name : 'ClyItemSelection',
	#superclass : 'Object',
	#traits : 'TIsEmpty',
	#classTraits : 'TIsEmpty classTrait',
	#instVars : [
		'items'
	],
	#category : 'Calypso-NavigationModel-Model',
	#package : 'Calypso-NavigationModel',
	#tag : 'Model'
}

{ #category : 'accessing' }
ClyItemSelection >> actualObjects [
	^items collect: [:each | each actualObject]
]

{ #category : 'accessing' }
ClyItemSelection >> detachedItems [
	"Selection manages own items in the way that they should not be in long use from outside.
	For example when items data source is changed my items could have null environment item inside
	accouring to selection update logic. So users should not break because of that.
	If users want to use selection items for long time (for example browser context wants)
	then they should ask for #detachedItems"

	^items collect: [:each | each copy]
]

{ #category : 'accessing' }
ClyItemSelection >> groupItemsByType [

	| groups |
	groups := IdentityDictionary new.

	items do: [ :each | | group |
		group := groups at: each type ifAbsentPut: [ OrderedCollection new ].
		group add: each actualObject].

	^groups
]

{ #category : 'accessing' }
ClyItemSelection >> groupItemsByTypeAndDo: typeAndItemsBlock [

	self groupItemsByType keysAndValuesDo: typeAndItemsBlock
]

{ #category : 'testing' }
ClyItemSelection >> hasSelectedItems [
	^self isEmpty not
]

{ #category : 'testing' }
ClyItemSelection >> includesActualObject: anObject [
	^items anySatisfy: [ :each | each includesActualObject: anObject ]
]

{ #category : 'testing' }
ClyItemSelection >> includesAllItems: browserItems [

	^browserItems allSatisfy: [ :each | items anySatisfy: [ :myItem | myItem isSameAs: each ] ]
]

{ #category : 'testing' }
ClyItemSelection >> includesItemsOf: itemTypeClass [

	^items anySatisfy: [ :each | each isBasedOnItemType: itemTypeClass ]
]

{ #category : 'testing' }
ClyItemSelection >> isEmpty [
	^items isEmpty
]

{ #category : 'testing' }
ClyItemSelection >> isMultipleSelected [
	^items size > 1
]

{ #category : 'testing' }
ClyItemSelection >> isSameAs: anotherSelection [

	self size = anotherSelection size ifFalse: [ ^false ].

	items with: anotherSelection items do: [ :myItem :anotherItem |
		myItem actualObject == anotherItem actualObject ifFalse: [ ^false ]].

	^true
]

{ #category : 'testing' }
ClyItemSelection >> isSingleSelected [
	^items size = 1
]

{ #category : 'accessing' }
ClyItemSelection >> items [
	^ items
]

{ #category : 'accessing' }
ClyItemSelection >> items: anObject [
	items := anObject
]

{ #category : 'accessing' }
ClyItemSelection >> lastSelectedItem [

	^items first " it is related to ordering logic in FastTable"
]

{ #category : 'printing' }
ClyItemSelection >> printOn: aStream [
	super printOn: aStream.

	aStream nextPut: $(.
	items do: [ :each | aStream nextPutAll: each name; nextPutAll: '; ' ].
	items ifNotEmpty: [ aStream skip: -2 ].
	aStream nextPut: $)
]

{ #category : 'accessing' }
ClyItemSelection >> size [
	^items size
]

{ #category : 'accessing' }
ClyItemSelection >> uniformActualObjects [

	| lastItem |
	self isEmpty ifTrue: [ ^#() ].
	lastItem := self lastSelectedItem.

	^(items allSatisfy: [:each | each isSameKindAs: lastItem ])
		ifTrue: [ items collect: [:each | each actualObject] ]
		ifFalse: [{lastItem actualObject}]
]
