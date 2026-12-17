Class {
	#name : 'BaselineOfTestCycleRoot',
	#superclass : 'BaselineOf',
	#category : 'Metacello-Tests',
	#package : 'Metacello-Tests'
}

{ #category : 'baselines' }
BaselineOfTestCycleRoot >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec package: 'CycleRoot'.
		spec baseline: 'TestCycleA' with: [ spec repository: 'http://repo.com' ] ]
]
