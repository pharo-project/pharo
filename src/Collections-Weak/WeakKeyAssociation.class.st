"
I am an association holding only weakly on my key and knowing my container.
I am implemented as an ephemeron that removes itself from my container on mourning.

Since I know my container, I am not shareable between different dictionaries.

"
Class {
	#name : 'WeakKeyAssociation',
	#superclass : 'Association',
	#type : 'ephemeron',
	#instVars : [
		'container'
	],
	#classVars : [
		'MournLocks'
	],
	#category : 'Collections-Weak-Dictionaries',
	#package : 'Collections-Weak',
	#tag : 'Dictionaries'
}

{ #category : 'synchronization' }
WeakKeyAssociation class >> criticalFor: aDictionary do: aBlock [

	| locks |
	locks := MournLocks ifNil: [
		         MournLocks := (1 to: 64) collect: [ :index | Mutex new ] ].
	^ (locks at: (aDictionary identityHash bitAnd: 63) + 1) critical: aBlock
]

{ #category : 'class initialization' }
WeakKeyAssociation class >> initialize [

	MournLocks := (1 to: 64) collect: [ :index | Mutex new ]
]

{ #category : 'accessing' }
WeakKeyAssociation >> container [

	^ container
]

{ #category : 'accessing' }
WeakKeyAssociation >> container: anObject [

	container := anObject
]

{ #category : 'finalization' }
WeakKeyAssociation >> mourn [

	container ifNotNil: [ :dict |
		self class
			criticalFor: dict
			do: [ dict finalizeMournedAssociation: self ] ]
]
