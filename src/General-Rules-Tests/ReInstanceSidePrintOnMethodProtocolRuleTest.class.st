"
A ReInstanceSidePrintOnMethodProtocolRuleTest is a test class for testing the behavior of ReInstanceSidePrintOnMethodProtocolRule
"
Class {
	#name : 'ReInstanceSidePrintOnMethodProtocolRuleTest',
	#superclass : 'ReProperInstanceMethodProtocolRuleTest',
	#category : 'General-Rules-Tests-Protocols',
	#package : 'General-Rules-Tests',
	#tag : 'Protocols'
}

{ #category : 'accessing' }
ReInstanceSidePrintOnMethodProtocolRuleTest >> properProtocolName [

	^ 'printing'
]

{ #category : 'accessing' }
ReInstanceSidePrintOnMethodProtocolRuleTest >> sampleMethod [

	^ 'printOn: aStream
	
	aStream nextPutAll: ''Hello'''
]

{ #category : 'accessing' }
ReInstanceSidePrintOnMethodProtocolRuleTest >> selector [

	^ #printOn:
]
