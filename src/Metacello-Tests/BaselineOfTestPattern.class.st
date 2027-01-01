"
A baseline to test a reference at a version pattern: it requires TestToLock2 at v1.*
"
Class {
	#name : 'BaselineOfTestPattern',
	#superclass : 'BaselineOf',
	#category : 'Metacello-Tests-Specs',
	#package : 'Metacello-Tests',
	#tag : 'Specs'
}

{ #category : 'testing' }
BaselineOfTestPattern class >> isProject [

	^ false
]

{ #category : 'baselines' }
BaselineOfTestPattern >> baseline: spec [
    <baseline>

    spec for: #common do: [
		spec package: 'Package1'.
		spec baseline: 'TestToLock2' with: [ spec repository: 'github://owner/project:v1.*/src' ] ]
]
