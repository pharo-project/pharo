"
A test baseline: it asks TestAtomicGroupsShared for its default group, after TestAtomicGroups asked it for Core.
"
Class {
	#name : 'BaselineOfTestAtomicGroupsLate',
	#superclass : 'BaselineOf',
	#category : 'Metacello-Tests-Specs',
	#package : 'Metacello-Tests',
	#tag : 'Specs'
}

{ #category : 'baselines' }
BaselineOfTestAtomicGroupsLate >> baseline: spec [

	<baseline>
	spec for: #common do: [ spec baseline: 'TestAtomicGroupsShared' with: [ spec repository: 'http://repo.com' ] ]
]
