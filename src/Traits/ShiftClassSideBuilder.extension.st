Extension { #name : 'ShiftClassSideBuilder' }

{ #category : '*Traits' }
ShiftClassSideBuilder >> traits: aCollection [
	"Pay attention that on class side we want to write traits: and not classTraits:"

	<reflection: 'Class structural modification - Fluid Builder class creation'>
	self classTraits: aCollection
]
