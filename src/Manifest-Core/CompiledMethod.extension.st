Extension { #name : 'CompiledMethod' }

{ #category : '*Manifest-Core' }
CompiledMethod >> criticClass [
	"Return the class of the receiver for the critic browser. This behavior may be folded later by changing the name of this method or using another one."

	^ self methodClass
]

{ #category : '*Manifest-Core' }
CompiledMethod >> criticTheNonMetaclassClass [
	"Return the class of the receiver for the critic browser. This behavior may be folded later by changing the name of this method or using another one."

	^ self methodClass instanceSide
]
