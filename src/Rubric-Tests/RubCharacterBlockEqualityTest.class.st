"
Unit tests verifying the = and hash contract on RubCharacterBlock.
"
Class {
	#name : 'RubCharacterBlockEqualityTest',
	#superclass : 'TestCase',
	#category : 'Rubric-Tests-Editing-Core',
	#package : 'Rubric-Tests',
	#tag : 'Editing-Core'
}

{ #category : 'tests' }
RubCharacterBlockEqualityTest >> testEqualStringIndexProducesEqualHashAcrossDifferentSurfaces [

	| first second set |
	first := RubCharacterBlock new
		         stringIndex: 7
		         topLeft: 0 @ 0
		         extent: 8 @ 14.
	second := RubCharacterBlock new
		          stringIndex: 7
		          topLeft: 50 @ 30
		          extent: 12 @ 18.
	self assert: first equals: second.
	self assert: first hash equals: second hash.
	set := Set with: first.
	self assert: (set includes: second)
]
