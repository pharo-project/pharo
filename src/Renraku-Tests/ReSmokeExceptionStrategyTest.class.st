Class {
	#name : 'ReSmokeExceptionStrategyTest',
	#superclass : 'ReExceptionStrategyBaseTest',
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'running' }
ReSmokeExceptionStrategyTest >> setUp [

	super setUp.
	ReBrokenRuleForTest enabled: true
]

{ #category : 'running' }
ReSmokeExceptionStrategyTest >> tearDown [

	ReBrokenRuleForTest enabled: false.
	super tearDown
]

{ #category : 'tests' }
ReSmokeExceptionStrategyTest >> testIgnore [
	| critiques |

	ReExceptionStrategy current: ReIgnoreExceptionStrategy.

	self shouldnt: [
			critiques := thisContext method method critiques ]
		raise: ReErrorForTests
]

{ #category : 'tests' }
ReSmokeExceptionStrategyTest >> testLog [
	| critiques method |
	method := thisContext method.

	ReExceptionStrategy current: ReLogExceptionStrategy.

	self shouldnt: [
		critiques := method critiques ]
		raise: ReErrorForTests.

	self assert: (critiques anySatisfy: [ :crit |
		(crit isKindOf: ReExceptionProperty) and: [
		 crit sourceAnchor entity = method and: [
		(crit message includesSubstring: ReBrokenRuleForTest errorMessage) and: [
		 crit stack callChainAnySatisfy: [ :context |
			context method = method ] ] ] ] ])
]

{ #category : 'tests' }
ReSmokeExceptionStrategyTest >> testPass [

	ReExceptionStrategy current: RePassExceptionStrategy.

	self should: [ thisContext method method critiques ]
		raise: ReErrorForTests
]
