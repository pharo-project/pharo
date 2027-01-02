"
Unit tests verifying the = and hash contract on CharacterBlock.
"
Class {
	#name : 'CharacterBlockEqualityTest',
	#superclass : 'TestCase',
	#category : 'Text-Tests-Base',
	#package : 'Text-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
CharacterBlockEqualityTest >> testEqualStringIndexProducesEqualHashAcrossDifferentBounds [

	| first second set |
	first := CharacterBlock new
		         stringIndex: 5
		         text: 'hello world' asText
		         topLeft: 0 @ 0
		         extent: 8 @ 14.
	second := CharacterBlock new
		          stringIndex: 5
		          text: 'hello world' asText
		          topLeft: 40 @ 20
		          extent: 10 @ 16.
	self assert: first equals: second.
	self assert: first hash equals: second hash.
	set := Set with: first.
	self assert: (set includes: second)
]
