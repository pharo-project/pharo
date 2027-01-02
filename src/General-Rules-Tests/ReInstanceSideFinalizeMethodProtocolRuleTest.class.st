"
A ReInstanceSideFinalizeMethodProtocolRuleTest is a test class for testing the behavior of ReInstanceSideFinalizeMethodProtocolRule
"
Class {
	#name : 'ReInstanceSideFinalizeMethodProtocolRuleTest',
	#superclass : 'ReProperInstanceMethodProtocolRuleTest',
	#category : 'General-Rules-Tests-Protocols',
	#package : 'General-Rules-Tests',
	#tag : 'Protocols'
}

{ #category : 'accessing' }
ReInstanceSideFinalizeMethodProtocolRuleTest >> properProtocolName [

	^ 'finalization'
]

{ #category : 'accessing' }
ReInstanceSideFinalizeMethodProtocolRuleTest >> sampleMethod [

	^ 'finalize
	^ self'
]

{ #category : 'accessing' }
ReInstanceSideFinalizeMethodProtocolRuleTest >> selector [ 

	^ #finalize
]
