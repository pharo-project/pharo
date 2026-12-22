Class {
	#name : 'BaselineOfTestAtomic',
	#superclass : 'BaselineOf',
	#category : 'Metacello-Tests-Specs',
	#package : 'Metacello-Tests',
	#tag : 'Specs'
}

{ #category : 'baselines' }
BaselineOfTestAtomic >> baseline: spec [
	<baseline>
	spec for: #common do: [ spec package: 'TestAtomicPackage' ]
]

{ #category : 'accessing' }
BaselineOfTestAtomic >> project [
	"Loaded atomically, as BaselineOfDisplay is for its cyclic packages"

	^ super project
		  loadType: #atomic;
		  yourself
]
