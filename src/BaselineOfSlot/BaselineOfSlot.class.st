Class {
	#name : 'BaselineOfSlot',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSlot',
	#package : 'BaselineOfSlot'
}

{ #category : 'baselines' }
BaselineOfSlot class >> corePackages [
	| groups |

	groups := self packagesOfGroupNamed: 'core-traits'.
	^ groups flatCollect: [ :e | self packagesOfGroupNamed: e ].
]

{ #category : 'baselines' }
BaselineOfSlot >> baseline: spec [
	<baseline>
	spec
		for: #common
		do: [ spec baseline: 'EnlumineurFormatter' with: [ spec loads: #('Core') ].
			spec baseline: 'MorphicCore'.

			spec
				"Undefined slots evaluate the class definition to rebuild it"
				package: 'OpalCompiler-UI' with: [ spec requires: #('MorphicCore') ];
				package: 'Slot-Examples';
				package: 'Slot-Tests' with: [ spec requires: #('Slot-Examples' 'VariablesLibrary' 'OpalCompiler-UI') ];
				package: 'VariablesLibrary';
				package: 'VariablesLibrary-Tests' with: [ spec requires: #('VariablesLibrary' 'Slot-Tests' 'EnlumineurFormatter') ].

			spec
				group: 'core' with: #('VariablesLibrary');
				group: 'Tests' with: #('Slot-Tests' 'VariablesLibrary-Tests') ]
]
