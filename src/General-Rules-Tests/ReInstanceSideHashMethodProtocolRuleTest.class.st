"
A ReInstanceSideHashMethodProtocolRuleTest is a test class for testing the behavior of ReInstanceSideHashMethodProtocolRule
"
Class {
	#name : 'ReInstanceSideHashMethodProtocolRuleTest',
	#superclass : 'ReProperInstanceMethodProtocolRuleTest',
	#category : 'General-Rules-Tests-Protocols',
	#package : 'General-Rules-Tests',
	#tag : 'Protocols'
}

{ #category : 'accessing' }
ReInstanceSideHashMethodProtocolRuleTest >> properProtocolName [

	^ 'comparing'
]

{ #category : 'accessing' }
ReInstanceSideHashMethodProtocolRuleTest >> sampleMethod [

	^ 'hash
	^ 3+4'
]

{ #category : 'accessing' }
ReInstanceSideHashMethodProtocolRuleTest >> selector [

	^ #hash
]
