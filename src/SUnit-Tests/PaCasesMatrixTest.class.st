"
Testing class
"
Class {
	#name : 'PaCasesMatrixTest',
	#superclass : 'PaAbstractExampleTest',
	#category : 'SUnit-Tests-Parametrized',
	#package : 'SUnit-Tests',
	#tag : 'Parametrized'
}

{ #category : 'building suites' }
PaCasesMatrixTest class >> testParameters [

	^ ParametrizedTestMatrix new
		addCase: { #option1 -> 'a'. #option2 -> 1};
		addCase: { #option1 -> 'b'. #option2 -> 2};
		addCase: { #option1 -> 'c'. #option2 -> 3};
		yourself
]
