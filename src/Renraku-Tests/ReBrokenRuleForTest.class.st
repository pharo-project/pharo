"
I am a broken rule: I signal an error when I check a method. I am disabled, and only the tests enable me.
"
Class {
	#name : 'ReBrokenRuleForTest',
	#superclass : 'ReAbstractRule',
	#category : 'Renraku-Tests-Resources',
	#package : 'Renraku-Tests',
	#tag : 'Resources'
}

{ #category : 'testing - interest' }
ReBrokenRuleForTest class >> checksMethod [

	^ true
]

{ #category : 'manifest' }
ReBrokenRuleForTest class >> enabledByDefault [

	^ false
]

{ #category : 'testing' }
ReBrokenRuleForTest class >> isVisible [
	"Only my tests see me, when they enable me"

	^ self enabled
]

{ #category : 'accessing' }
ReBrokenRuleForTest class >> ruleName [

	^ 'Broken, for tests'
]

{ #category : 'accessing' }
ReBrokenRuleForTest class >> errorMessage [

	^ 'test message'
]

{ #category : 'running' }
ReBrokenRuleForTest >> check: aMethod forCritiquesDo: aBlock [

	ReErrorForTests signal: self class errorMessage
]
