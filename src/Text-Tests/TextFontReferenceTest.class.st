"
SUnit tests for TextFontReference
"
Class {
	#name : 'TextFontReferenceTest',
	#superclass : 'HashAndEqualsTestCase',
	#category : 'Text-Tests-Base',
	#package : 'Text-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
TextFontReferenceTest >> setUp [
	super setUp.
	prototypes
		add: (TextFontReference
				toFont: (StrikeFont familyName: 'NewYork' size: 15))
]

{ #category : 'tests' }
TextFontReferenceTest >> testEqualityUsesSuperclassFontNumber [

	| font ref1 ref2 ref3 |
	font := StrikeFont familyName: 'NewYork' size: 15.
	ref1 := (TextFontReference toFont: font) fontNumber: 1; yourself.
	ref2 := (TextFontReference toFont: font) fontNumber: 2; yourself.
	ref3 := (TextFontReference toFont: font) fontNumber: 1; yourself.

	self deny: ref1 equals: ref2.
	self assert: ref1 equals: ref3.
	self assert: ref1 hash equals: ref3 hash
]

{ #category : 'accessing' }
TextFontReferenceTest >> testFont [
	| font text |
	font := LogicalFont familyName: 'Source Sans Pro' pointSize: 8.
	text := 'Hello' asText addAttribute: (TextFontReference toFont: font).
	"Querry the font in this text"
	self assert: (text runs at: 1) first font equals: font
]
