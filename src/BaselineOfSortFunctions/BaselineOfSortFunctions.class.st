Class {
	#name : 'BaselineOfSortFunctions',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSortFunctions',
	#package : 'BaselineOfSortFunctions'
}

{ #category : 'baselines' }
BaselineOfSortFunctions >> baseline: spec [
	<baseline>
	spec for: #'common' do: [
		"SortFunctions-Core extends Text, defined in Text-Core"
		spec baseline: 'Fonts' with: [ spec loads: #( 'Core' ) ].
		spec 
			package: 'SortFunctions-Core' with: [ spec requires: #( 'Fonts' ) ];
			package: 'SortFunctions-Tests' with: [ spec requires: #( 'SortFunctions-Core') ].
		spec 
			group: 'Core' with: #('SortFunctions-Core');
			group: 'Tests' with: #('SortFunctions-Tests');
			group: 'default' with: #('Core' 'Tests') ]
]
