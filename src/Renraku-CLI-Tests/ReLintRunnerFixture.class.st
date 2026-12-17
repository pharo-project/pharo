"
I hold code for ReLintRunnerTest to lint: one method breaks ReLintRunnerTestRule, one does not. An extension method of this package on Object breaks it too.
"
Class {
	#name : 'ReLintRunnerFixture',
	#superclass : 'Object',
	#category : 'Renraku-CLI-Tests',
	#package : 'Renraku-CLI-Tests'
}

{ #category : 'examples' }
ReLintRunnerFixture >> clean [

	^ 1
]

{ #category : 'examples' }
ReLintRunnerFixture >> lintRunnerTestViolation [

	^ 2
]

{ #category : 'examples' }
ReLintRunnerFixture >> violation [

	^ self lintRunnerTestViolation
]
