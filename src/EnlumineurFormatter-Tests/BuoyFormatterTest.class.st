"
Tests for BuoyFormatter dynamic array formatting.
"
Class {
	#name : 'BuoyFormatterTest',
	#superclass : 'TestCase',
	#category : 'EnlumineurFormatter-Tests',
	#package : 'EnlumineurFormatter-Tests'
}

{ #category : 'private' }
BuoyFormatterTest >> formatExpression: aString maxLineLength: anInteger [

	| formatter |
	formatter := BuoyFormatter new.
	formatter installNewContext: EFContext new.
	formatter maxLineLength: anInteger.
	^ formatter format: (OCParser parseExpression: aString)
]

{ #category : 'tests' }
BuoyFormatterTest >> testDynamicArrayElementThatDoesNotFitStartsANewLine [
	"The short element is written first: only the next one tells that the line would be too long."

	self
		assert: (self formatExpression: '{ 1. ''abcdefghijklmnop''. 2 }' maxLineLength: 20)
		equals: '{ 1.
	''abcdefghijklmnop''.
	2 }'
]

{ #category : 'tests' }
BuoyFormatterTest >> testDynamicArrayShortElementAfterALongOneStaysOnTheLine [

	self
		assert: (self formatExpression: '{ ''abcdefghijklmnop''. 2 }' maxLineLength: 30)
		equals: '{ ''abcdefghijklmnop''. 2 }'
]
