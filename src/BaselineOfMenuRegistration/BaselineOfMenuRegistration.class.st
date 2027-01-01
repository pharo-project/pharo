"
Baseline managing the MenuRegistration project for the Pharo bootstrap.

Load type: 
- linear
"
Class {
	#name : 'BaselineOfMenuRegistration',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfMenuRegistration',
	#package : 'BaselineOfMenuRegistration'
}

{ #category : 'baselines' }
BaselineOfMenuRegistration >> baseline: spec [ 
	<baseline>
	spec for: #common do: [
		"Menu item icons are form sets"
		spec baseline: 'Display' with: [ spec loads: #Core ].
		spec package: 'MenuRegistration' with: [ spec requires: #( 'Display' ) ].
	].
]
