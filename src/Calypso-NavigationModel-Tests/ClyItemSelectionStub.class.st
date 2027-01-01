"
I am the selection of a list that has no widget: I select among my `listedItems`, and remember whether I was asked to do it silently.
"
Class {
	#name : 'ClyItemSelectionStub',
	#superclass : 'ClyItemSelection',
	#instVars : [
		'listedItems',
		'isSilent'
	],
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'queries' }
ClyItemSelectionStub >> findItemsSimilarTo: browserItems [

	^ listedItems select: [ :each | browserItems anySatisfy: [ :sample | sample name = each name ] ]
]

{ #category : 'queries' }
ClyItemSelectionStub >> findItemsWith: actualObjects [

	^ listedItems select: [ :each | actualObjects includes: each actualObject ]
]

{ #category : 'initialization' }
ClyItemSelectionStub >> initialize [

	super initialize.
	isSilent := true
]

{ #category : 'accessing' }
ClyItemSelectionStub >> isSilent [

	^ isSilent
]

{ #category : 'accessing' }
ClyItemSelectionStub >> listedItems: browserItems [

	listedItems := browserItems
]

{ #category : 'controlling' }
ClyItemSelectionStub >> restoreDesiredSelectionWith: newItems silently: aBoolean [

	items := newItems.
	isSilent := aBoolean
]
