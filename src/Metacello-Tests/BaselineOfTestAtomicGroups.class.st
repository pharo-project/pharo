"
A test baseline: TestAtomicGroups asks TestAtomicGroupsShared for its Core group, then requires TestAtomicGroupsLate, which asks TestAtomicGroupsShared for its default group.
"
Class {
	#name : 'BaselineOfTestAtomicGroups',
	#superclass : 'BaselineOf',
	#category : 'Metacello-Tests-Specs',
	#package : 'Metacello-Tests',
	#tag : 'Specs'
}

{ #category : 'baselines' }
BaselineOfTestAtomicGroups >> baseline: spec [

	<baseline>
	spec for: #common do: [
			spec baseline: 'TestAtomicGroupsShared' with: [
					spec
						repository: 'http://repo.com';
						loads: 'Core' ].
			spec baseline: 'TestAtomicGroupsLate' with: [ spec repository: 'http://repo.com' ] ]
]
