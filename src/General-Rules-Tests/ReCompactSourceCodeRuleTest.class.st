"
A ReCompactSourceCodeRuleTest is a test class for testing the behavior of ReCompactSourceCodeRule
"
Class {
	#name : 'ReCompactSourceCodeRuleTest',
	#superclass : 'TestCase',
	#category : 'General-Rules-Tests-Style',
	#package : 'General-Rules-Tests',
	#tag : 'Style'
}

{ #category : 'tests' }
ReCompactSourceCodeRuleTest >> testCriticizeFinalDotIsEnabledByDefault [

	self assert: ReCompactSourceCodeRule criticizeFinalDotInMethodBody
]
