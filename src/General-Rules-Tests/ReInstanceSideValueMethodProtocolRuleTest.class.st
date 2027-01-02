"
A ReInstanceSideValueMethodProtocolRuleTest is a test class for testing the behavior of ReInstanceSideValueMethodProtocolRule
"
Class {
	#name : 'ReInstanceSideValueMethodProtocolRuleTest',
	#superclass : 'ReProperInstanceMethodProtocolRuleTest',
	#category : 'General-Rules-Tests-Protocols',
	#package : 'General-Rules-Tests',
	#tag : 'Protocols'
}

{ #category : 'accessing' }
ReInstanceSideValueMethodProtocolRuleTest >> properProtocolName [

	^ 'evaluating'
]

{ #category : 'accessing' }
ReInstanceSideValueMethodProtocolRuleTest >> sampleMethod [

	^ 'value
	
	^ self'
]

{ #category : 'accessing' }
ReInstanceSideValueMethodProtocolRuleTest >> selector [

	^ #value
]
