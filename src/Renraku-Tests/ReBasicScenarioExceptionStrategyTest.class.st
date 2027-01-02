Class {
	#name : 'ReBasicScenarioExceptionStrategyTest',
	#superclass : 'ReExceptionStrategyBaseTest',
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'tests' }
ReBasicScenarioExceptionStrategyTest >> testIgnore [
	| critiques |
	ReExceptionStrategy current: ReIgnoreExceptionStrategy.

	self shouldnt: [ critiques := self validationScenario ] raise: ReErrorForTests.

	self assertEmpty: critiques
]

{ #category : 'tests' }
ReBasicScenarioExceptionStrategyTest >> testLog [
	| critiques |

	ReExceptionStrategy current: ReLogExceptionStrategy.

	self
		shouldnt: [
			critiques := self validationScenario  ]
		raise: ReErrorForTests.

	self assert: critiques isNotEmpty.
	self assert: (
		critiques anySatisfy: [ :crit |
		 (crit isKindOf: ReExceptionProperty) and: [
			crit message includesSubstring: self errorMessage ] ])
]

{ #category : 'tests' }
ReBasicScenarioExceptionStrategyTest >> testPass [

	ReExceptionStrategy current: RePassExceptionStrategy.

	self
		should: [ self validationScenario  ]
		raise: ReErrorForTests
]

{ #category : 'helpers' }
ReBasicScenarioExceptionStrategyTest >> validationScenario [
	| critiques |

	critiques := Set new.

	[ ReErrorForTests signal: self errorMessage ]
		on: Error
		do: [ :er |
			ReExceptionStrategy current
				handle: er
				about: self
				forPropertiesDo: [ :prop |
					critiques add: prop ] ].

	^ critiques
]
