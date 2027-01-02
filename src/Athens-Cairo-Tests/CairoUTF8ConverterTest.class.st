"
A CairoUTF8ConverterTest is a test class for testing the behavior of CairoUTF8Converter
"
Class {
	#name : 'CairoUTF8ConverterTest',
	#superclass : 'TestCase',
	#instVars : [
		'encoder'
	],
	#category : 'Athens-Cairo-Tests-Text',
	#package : 'Athens-Cairo-Tests',
	#tag : 'Text'
}

{ #category : 'running' }
CairoUTF8ConverterTest >> setUp [
	super setUp.
	encoder := CairoUTF8Converter new
]

{ #category : 'tests' }
CairoUTF8ConverterTest >> testConvertFromToNullTerminatesAfterShorterString [

	| len |
	len := encoder convert: 'abcdef' from: 1 to: 6.
	self assert: len equals: 6.
	len := encoder convert: 'x' from: 1 to: 1.
	self assert: len equals: 1.
	self assert: (encoder buffer first: 2) equals: #[ 120 0 ]
]

{ #category : 'tests' }
CairoUTF8ConverterTest >> testEncodingString [
	|  pos |
	pos := encoder convert: 'abc' from: 1 to: 3.

	self assert: pos equals: 3.
	self assert: (encoder buffer first:3) equals: #[97 98 99]
]

{ #category : 'tests' }
CairoUTF8ConverterTest >> testGetGlyphWidthPassesNullTerminatedBuffer [

	| fontStub extentsStubClass extentsStub renderer width |
	fontStub := Object newAnonymousSubclass new.
	fontStub class compile: 'getExtentsOf: aBuffer into: anExtents
		anExtents record: (aBuffer copyUpTo: 0)'.
	extentsStubClass := Object newAnonymousSubclass.
	extentsStubClass addInstVarNamed: 'lastBytes'.
	extentsStubClass
		compile: 'record: bytes lastBytes := bytes';
		compile: 'lastBytes ^ lastBytes';
		compile: 'x_advance ^ lastBytes size'.
	extentsStub := extentsStubClass new.
	renderer := CairoFreetypeFontRenderer basicNew.
	renderer instVarNamed: 'utfConverter' put: encoder.
	renderer instVarNamed: 'font' put: fontStub.
	renderer instVarNamed: 'glyphExtents' put: extentsStub.

	encoder convert: 'MMMMMM' from: 1 to: 6.
	width := renderer getGlyphWidth: $i.
	self assert: width equals: 1.
	self assert: (extentsStub instVarNamed: 'lastBytes') equals: #[ 105 ]
]

{ #category : 'tests' }
CairoUTF8ConverterTest >> testReusingConverterShouldReplaceOldData [
	| buf |
	buf := encoder convertChar: 223 asCharacter.
	self assert: (buf first: 3) equals: #[195 159 0].
	buf := encoder convertChar: $b.
	self assert: (buf first: 2) equals: #[98 0]
]

{ #category : 'tests' }
CairoUTF8ConverterTest >> testUnicodencodingShouldTerminateWithNull [
	| buf |
	buf := encoder convertChar: $a.
	self assert: (buf first: 2) equals: #[ 97 0 ]
]
