"
Unit tests for reflexivity, symmetry, species safety, and hash consistency on VTermOutputFont, VTermOutputBackground, VTermDefaultColor, and VTermOutputStyle.
"
Class {
	#name : 'VTermOutputStyleEqualityTest',
	#superclass : 'TestCase',
	#category : 'System-CommandLineHandler-Tests-Base',
	#package : 'System-CommandLineHandler-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
VTermOutputStyleEqualityTest >> testBackgroundEqualityAndHash [

	| defaultA defaultB redA redB |
	defaultA := VTermOutputBackground new.
	defaultB := VTermOutputBackground new.
	redA := VTermOutputBackground new red; yourself.
	redB := VTermOutputBackground new red; yourself.
	self assert: defaultA equals: defaultB.
	self assert: defaultA hash equals: defaultB hash.
	self assert: redA equals: redA.
	self assert: redA equals: redB.
	self assert: redA hash equals: redB hash.
	self deny: redA equals: defaultA.
	self deny: defaultA equals: VTermOutputFont new.
	self deny: defaultA equals: nil
]

{ #category : 'tests' }
VTermOutputStyleEqualityTest >> testFontEqualityAndHash [

	| defaultA defaultB blueA blueB |
	defaultA := VTermOutputFont new.
	defaultB := VTermOutputFont new.
	blueA := VTermOutputFont new blue; yourself.
	blueB := VTermOutputFont new blue; yourself.
	self assert: defaultA equals: defaultB.
	self assert: defaultA hash equals: defaultB hash.
	self assert: blueA equals: blueA.
	self assert: blueA equals: blueB.
	self assert: blueA hash equals: blueB hash.
	self deny: blueA equals: defaultA.
	self deny: defaultA equals: 42
]

{ #category : 'tests' }
VTermOutputStyleEqualityTest >> testStyleEqualityAndHash [

	| styleA styleB |
	styleA := VTermOutputStyle new.
	styleB := VTermOutputStyle new.
	self assert: styleA equals: styleB.
	self assert: styleA hash equals: styleB hash.
	styleA font red.
	styleA addStyle: 'bold'.
	self deny: styleA equals: styleB.
	styleB font red.
	styleB addStyle: 'bold'.
	self assert: styleA equals: styleB.
	self assert: styleA hash equals: styleB hash.
	self deny: styleA equals: 'not a style'
]
