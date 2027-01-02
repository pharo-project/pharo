"
A ReInstanceSideEqualsMethodProtocolRuleTest is a test class for testing the behavior of ReInstanceSideEqualsMethodProtocolRule
"
Class {
	#name : 'ReInstanceSideEqualsMethodProtocolRuleTest',
	#superclass : 'ReProperInstanceMethodProtocolRuleTest',
	#category : 'General-Rules-Tests-Protocols',
	#package : 'General-Rules-Tests',
	#tag : 'Protocols'
}

{ #category : 'accessing' }
ReInstanceSideEqualsMethodProtocolRuleTest >> properProtocolName [

	^ 'comparing'
]

{ #category : 'accessing' }
ReInstanceSideEqualsMethodProtocolRuleTest >> sampleMethod [

	^ '= anotherObject
	^ false'
]

{ #category : 'accessing' }
ReInstanceSideEqualsMethodProtocolRuleTest >> selector [

	^ #=
]
