Extension { #name : 'WeakValueDictionary' }

{ #category : '*Calypso-NavigationModel' }
WeakValueDictionary >> clyCleanGarbage [

	| oldElements |
	(array anySatisfy: [ :ass | ass isNotNil and: [ ass value isNil ] ])
		ifFalse: [ ^ self ].
	oldElements := array.
	array := Array new: oldElements size.
	tally := 0.
	1 to: oldElements size do: [ :index |
		(oldElements at: index) ifNotNil: [ :association |
			association value ifNotNil: [
				array
					at: (self scanForEmptySlotFor: association key)
					put: association.
				tally := tally + 1 ] ] ]
]

{ #category : '*Calypso-NavigationModel' }
WeakValueDictionary >> clyIncludesCleanedKey: key [
	"Answer whether the receiver has an association for key whose value was collected as garbage."

	^ (self array at: (self scanFor: key))
		ifNil: [ false ]
		ifNotNil: [ :assoc | assoc value isNil ]
]
