Extension { #name : 'Dictionary' }

{ #category : '*Collections-Weak' }
Dictionary >> finalizeMournedAssociation: anAssociation [
	"Remove anAssociation by identity only if it is still stored in the receiver."

	| index |
	anAssociation container == self ifFalse: [ ^ self ].
	anAssociation container: nil.
	array ifEmpty: [ ^ self ].
	index := self scanFor: anAssociation key.
	(index > 0 and: [ (array at: index) == anAssociation ]) ifFalse: [
		index := array identityIndexOf: anAssociation ifAbsent: [ ^ self ] ].
	array at: index put: nil.
	tally := tally - 1.
	self fixCollisionsFrom: index
]
