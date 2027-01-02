"
A test baseline loaded atomically, whose default group includes its Core group, as in BaselineOfDisplay.
"
Class {
	#name : 'BaselineOfTestAtomicGroupsShared',
	#superclass : 'BaselineOf',
	#category : 'Metacello-Tests-Specs',
	#package : 'Metacello-Tests',
	#tag : 'Specs'
}

{ #category : 'baselines' }
BaselineOfTestAtomicGroupsShared >> baseline: spec [

	<baseline>
	spec for: #common do: [
			spec
				package: 'AtomicCore';
				package: 'AtomicExtra'.
			spec
				group: 'default' with: #( 'Core' 'AtomicExtra' );
				group: 'Core' with: #( 'AtomicCore' ) ]
]

{ #category : 'accessing' }
BaselineOfTestAtomicGroupsShared >> project [

	^ super project
		  loadType: #atomic;
		  yourself
]
