"
I am a rule for the tests: I report a critique about each method. I am not visible, so the tools do not use me.
"
Class {
	#name : 'ReAllMethodsRuleForTests',
	#superclass : 'ReAbstractRule',
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'testing - interest' }
ReAllMethodsRuleForTests class >> checksMethod [

	^ true
]

{ #category : 'testing' }
ReAllMethodsRuleForTests class >> isVisible [

	^ false
]

{ #category : 'accessing' }
ReAllMethodsRuleForTests class >> ruleName [

	^ 'All methods, for the tests'
]

{ #category : 'running' }
ReAllMethodsRuleForTests >> basicCheck: aMethod [

	^ true
]
