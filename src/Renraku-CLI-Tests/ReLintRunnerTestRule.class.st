"
I am a rule for ReLintRunnerTest: I report every send of #lintRunnerTestViolation, which only ReLintRunnerFixture and its extension send.
"
Class {
	#name : 'ReLintRunnerTestRule',
	#superclass : 'ReNodeBasedRule',
	#category : 'Renraku-CLI-Tests',
	#package : 'Renraku-CLI-Tests'
}

{ #category : 'accessing' }
ReLintRunnerTestRule class >> ruleName [

	^ 'Sends lintRunnerTestViolation'
]

{ #category : 'accessing' }
ReLintRunnerTestRule class >> uniqueIdentifierName [

	^ 'ReLintRunnerTestRule'
]

{ #category : 'running' }
ReLintRunnerTestRule >> basicCheck: aNode [

	^ aNode isMessage and: [ aNode selector = #lintRunnerTestViolation ]
]
