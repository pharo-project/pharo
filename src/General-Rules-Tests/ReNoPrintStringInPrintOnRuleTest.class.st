Class {
	#name : 'ReNoPrintStringInPrintOnRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Optimization',
	#package : 'General-Rules-Tests',
	#tag : 'Optimization'
}

{ #category : 'printing' }
ReNoPrintStringInPrintOnRuleTest >> printOn: aStream [
	"I violate my rule on not using pringString inside a printOn:"
	super printOn: aStream.
	3 factorial printString.
	2 even ifFalse: [ 3.14 printString ]
]

{ #category : 'tests' }
ReNoPrintStringInPrintOnRuleTest >> testBasicCheck [

	self assert: (self myCritiquesOnMethod: RePrintStringInPrintOnFixture >> #printOn:) size equals: 1
]

{ #category : 'tests' }
ReNoPrintStringInPrintOnRuleTest >> testRuleNotViolated [

	self assertEmpty: (self myCritiquesOnMethod: RePrintInPrintOnFixture >> #printOn:)
]

{ #category : 'tests' }
ReNoPrintStringInPrintOnRuleTest >> testRule [
	|method critiques|
	method := self class >> #printOn:.
	critiques := OrderedCollection new.
	ReNoPrintStringInPrintOnRule new check: method forCritiquesDo:[:critique | critiques add: critique].

	self assert: critiques size equals: 2.
	self assert: critiques first sourceAnchor interval equals: (108 to: 130)
]
