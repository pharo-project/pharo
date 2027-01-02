"
A ReInstanceSideBaselineMethodProtocolRuleTest is a test class for testing the behavior of ReInstanceSideBaselineMethodProtocolRule
"
Class {
	#name : 'ReInstanceSideBaselineMethodProtocolRuleTest',
	#superclass : 'ReProperInstanceMethodProtocolRuleTest',
	#category : 'General-Rules-Tests-Protocols',
	#package : 'General-Rules-Tests',
	#tag : 'Protocols'
}

{ #category : 'accessing' }
ReInstanceSideBaselineMethodProtocolRuleTest >> properProtocolName [

	^ 'baselines'
]

{ #category : 'accessing' }
ReInstanceSideBaselineMethodProtocolRuleTest >> sampleMethod [

	^ 'baseline: spec
	^ self'
]

{ #category : 'accessing' }
ReInstanceSideBaselineMethodProtocolRuleTest >> selector [

	^ #baseline:
]
