"
I am an object with a name that the tests show as a browser item.
"
Class {
	#name : 'ClyExampleItem',
	#superclass : 'Object',
	#instVars : [
		'name'
	],
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'converting' }
ClyExampleItem class >> convertToCalypsoBrowserItem: anItem [

	^ ClyBrowserItem named: anItem name with: anItem
]

{ #category : 'instance creation' }
ClyExampleItem class >> named: aString [

	^ self new
		  name: aString;
		  yourself
]

{ #category : 'accessing' }
ClyExampleItem >> name [

	^ name
]

{ #category : 'accessing' }
ClyExampleItem >> name: aString [

	name := aString
]

{ #category : 'printing' }
ClyExampleItem >> printOn: aStream [

	super printOn: aStream.
	aStream
		nextPut: $(;
		nextPutAll: name;
		nextPut: $)
]
