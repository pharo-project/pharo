Extension { #name : 'Array' }

{ #category : '*Traits' }
Array >> asTraitComposition [

	self ifEmpty: [ ^ TaEmptyComposition new ].
	self size = 1 ifTrue: [ ^ self first asTraitComposition ].
	^ TaSequence withAll: (self collect: [ :each | each asTraitComposition ])
]
