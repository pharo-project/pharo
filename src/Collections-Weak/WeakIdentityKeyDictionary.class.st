"
I am an identity dictionary holding only weakly on my keys.
When one of my keys is garbage collected, the key->value association is removed from the dictionary.

Internally I use WeakKeyAssociation objects that know myself as their container.
WeakKeyAssociation are implemented as ephemerons and get mourned when their key is only known from itself.
On mourn, the association asks the container to remove itself.
"
Class {
	#name : 'WeakIdentityKeyDictionary',
	#superclass : 'IdentityDictionary',
	#category : 'Collections-Weak-Dictionaries',
	#package : 'Collections-Weak',
	#tag : 'Dictionaries'
}

{ #category : 'adding' }
WeakIdentityKeyDictionary >> add: anAssociation [
	
	"Installs a copy of the association in myself.
	I cannot add the association because they are not shareable between weak key dictionaries, it needs myself as container.
	Moreover, I can only contain weak key associations, and not any association."
	self at: anAssociation key put: anAssociation value.

	"Return a copy of the association.
	This is not the real association in the weak dictionary"
	^ anAssociation
]

{ #category : 'accessing' }
WeakIdentityKeyDictionary >> associationAt: key ifAbsent: aBlock [

	^ (self lookupOrLockedAssociationFor: key) ifNil: [ aBlock value ]
]

{ #category : 'accessing' }
WeakIdentityKeyDictionary >> associationAt: key ifPresent: aBlock [

	^ (self lookupOrLockedAssociationFor: key) ifNotNil: [ :assoc |
		  aBlock cull: assoc ]
]

{ #category : 'enumerating' }
WeakIdentityKeyDictionary >> associationsDo: aBlock [

	| snapshot |
	snapshot := WeakKeyAssociation criticalFor: self do: [
		            tally = 0
			            ifTrue: [ #(  ) ]
			            ifFalse: [ array select: [ :each | each isNotNil ] ] ].
	snapshot do: aBlock
]

{ #category : 'accessing' }
WeakIdentityKeyDictionary >> at: key ifAbsent: aBlock [

	^ (self lookupOrLockedAssociationFor: key)
		  ifNil: [ aBlock value ]
		  ifNotNil: [ :assoc | assoc value ]
]

{ #category : 'accessing' }
WeakIdentityKeyDictionary >> at: key ifPresent: aBlock [

	^ (self lookupOrLockedAssociationFor: key) ifNotNil: [ :assoc |
		  aBlock cull: assoc value ]
]

{ #category : 'accessing' }
WeakIdentityKeyDictionary >> at: key put: anObject [
	"Set the value at key to be anObject.  If key is not found, create a
	new entry for key and set is value to anObject. Answer anObject."

	^ WeakKeyAssociation criticalFor: self do: [
		  | index assoc |
		  index := self findElementOrNil: key.
		  assoc := self array at: index.
		  assoc
			  ifNil: [
				  self
					  atNewIndex: index
					  put: ((WeakKeyAssociation key: key value: anObject) container: self) ]
			  ifNotNil: [ assoc value: anObject ].
		  anObject ]
]

{ #category : 'accessing' }
WeakIdentityKeyDictionary >> at: key update: updateBlock initial: initBlockOrValue [

	| newValue |
	newValue := (self lookupOrLockedAssociationFor: key)
		            ifNil: [ initBlockOrValue value ]
		            ifNotNil: [ :assoc | updateBlock value: assoc value ].
	^ self at: key put: newValue
]

{ #category : 'private' }
WeakIdentityKeyDictionary >> compact [

	WeakKeyAssociation criticalFor: self do: [ super compact ]
]

{ #category : 'copying' }
WeakIdentityKeyDictionary >> copy [

	^ WeakKeyAssociation criticalFor: self do: [ super copy ]
]

{ #category : 'private' }
WeakIdentityKeyDictionary >> grow [

	WeakKeyAssociation criticalFor: self do: [ super grow ]
]

{ #category : 'private' }
WeakIdentityKeyDictionary >> growTo: anInteger [

	WeakKeyAssociation criticalFor: self do: [
		| oldArray newArray newTally |
		oldArray := array.
		newArray := Array new: anInteger.
		newTally := 0.
		1 to: oldArray size do: [ :index |
			(oldArray at: index) ifNotNil: [ :assoc |
				self insertAssociation: assoc intoArray: newArray.
				newTally := newTally + 1 ] ].
		array := newArray.
		tally := newTally ]
]

{ #category : 'testing' }
WeakIdentityKeyDictionary >> includesKey: key [

	^ (self lookupOrLockedAssociationFor: key) isNotNil
]

{ #category : 'private' }
WeakIdentityKeyDictionary >> insertAssociation: anAssociation intoArray: targetArray [

	| finish start |
	finish := targetArray size.
	start := anAssociation key identityHash \\ finish + 1.
	start to: finish do: [ :index |
		(targetArray at: index) ifNil: [
			targetArray at: index put: anAssociation.
			^ self ] ].
	1 to: start - 1 do: [ :index |
		(targetArray at: index) ifNil: [
			targetArray at: index put: anAssociation.
			^ self ] ]
]

{ #category : 'private' }
WeakIdentityKeyDictionary >> lookupAssociationFor: key in: anArray [

	| finish start element |
	finish := anArray size.
	finish = 0 ifTrue: [ ^ nil ].
	start := key identityHash \\ finish + 1.
	start to: finish do: [ :index |
		(element := anArray at: index) ifNil: [ ^ nil ].
		element key == key ifTrue: [ ^ element ] ].
	1 to: start - 1 do: [ :index |
		(element := anArray at: index) ifNil: [ ^ nil ].
		element key == key ifTrue: [ ^ element ] ].
	^ nil
]

{ #category : 'private' }
WeakIdentityKeyDictionary >> lookupOrLockedAssociationFor: key [

	| assoc |
	assoc := self lookupAssociationFor: key in: array.
	(assoc isNotNil and: [ assoc container == self ]) ifTrue: [ ^ assoc ].
	^ WeakKeyAssociation
		  criticalFor: self
		  do: [ array at: (self findElementOrNil: key) ]
]

{ #category : 'copying' }
WeakIdentityKeyDictionary >> postCopy [
	"Must copy the associations and tell them I (the copy) am their new container"

	array := self array collect: [ :assoc |
		         assoc ifNotNil: [
			         assoc copy
				         container: self;
				         yourself ] ]
]

{ #category : 'private' }
WeakIdentityKeyDictionary >> rehash [

	WeakKeyAssociation criticalFor: self do: [ super rehash ]
]

{ #category : 'removing' }
WeakIdentityKeyDictionary >> removeAll [

	WeakKeyAssociation criticalFor: self do: [
		1 to: array size do: [ :index |
			(array at: index) ifNotNil: [ :assoc | assoc container: nil ] ].
		super removeAll ]
]

{ #category : 'removing' }
WeakIdentityKeyDictionary >> removeKey: key ifAbsent: aBlock [

	| removed found |
	removed := nil.
	found := false.
	WeakKeyAssociation criticalFor: self do: [
		| index |
		index := self findElementOrNil: key.
		(array at: index) ifNotNil: [ :assoc |
			found := true.
			removed := assoc value.
			assoc container: nil.
			array at: index put: nil.
			tally := tally - 1.
			self fixCollisionsFrom: index ] ].
	^ found
		  ifTrue: [ removed ]
		  ifFalse: [ aBlock value ]
]

{ #category : 'enumerating' }
WeakIdentityKeyDictionary >> valuesDo: aBlock [

	| snapshot |
	snapshot := WeakKeyAssociation criticalFor: self do: [
		            tally = 0
			            ifTrue: [ #(  ) ]
			            ifFalse: [ array select: [ :each | each isNotNil ] ] ].
	snapshot do: [ :assoc | aBlock value: assoc value ]
]
