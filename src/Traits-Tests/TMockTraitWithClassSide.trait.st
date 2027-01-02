"
A trait with a variable and methods on the class side
"
Trait {
	#name : 'TMockTraitWithClassSide',
	#classInstVars : [
		'a'
	],
	#category : 'Traits-Tests-Mocks',
	#package : 'Traits-Tests',
	#tag : 'Mocks'
}

{ #category : 'accessing' }
TMockTraitWithClassSide classSide >> a [

	^ a
]

{ #category : 'accessing' }
TMockTraitWithClassSide classSide >> a: anObject [

	a := anObject
]
