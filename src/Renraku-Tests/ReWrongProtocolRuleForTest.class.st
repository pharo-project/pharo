"
I am a rule on methods: I criticize the methods in the protocol 'wrong protocol'. I am disabled, and only the tests enable me.
"
Class {
	#name : 'ReWrongProtocolRuleForTest',
	#superclass : 'ReAbstractRule',
	#category : 'Renraku-Tests-Resources',
	#package : 'Renraku-Tests',
	#tag : 'Resources'
}

{ #category : 'testing - interest' }
ReWrongProtocolRuleForTest class >> checksMethod [

	^ true
]

{ #category : 'manifest' }
ReWrongProtocolRuleForTest class >> enabledByDefault [

	^ false
]

{ #category : 'testing' }
ReWrongProtocolRuleForTest class >> isVisible [
	"Only my tests see me, when they enable me"

	^ self enabled
]

{ #category : 'accessing' }
ReWrongProtocolRuleForTest class >> ruleName [

	^ 'Wrong protocol, for tests'
]

{ #category : 'running' }
ReWrongProtocolRuleForTest >> basicCheck: aMethod [

	^ aMethod protocolName = #'wrong protocol'
]
