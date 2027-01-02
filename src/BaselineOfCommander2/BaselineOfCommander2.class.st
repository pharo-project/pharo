Class {
	#name : 'BaselineOfCommander2',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCommander2',
	#package : 'BaselineOfCommander2'
}

{ #category : 'baselines' }
BaselineOfCommander2 >> baseline: spec [
	<baseline>
	
	spec for: #common do: [ 
		spec 
			baseline: 'Keymapping' with: [ spec loads: #('Core') ];
			baseline: 'MorphicWidgets'.
		spec
			package: 'Commander2';
			"The icons come from the UI theme, defined in Morphic-Widgets"
			package: 'Commander2-UI' with: [ spec requires: #('Commander2' 'MorphicWidgets') ];
			package: 'Commander2-Tests' with: [ spec requires: #('Commander2') ];
			package: 'Commander2-UI-Tests' with: [ spec requires: #('Commander2-UI' 'Keymapping') ];
			package: 'Commander2-V2ReleaseMigrator'.
		spec
			group: 'Core' with: #('Commander2');
			group: 'ui' with: #('Commander2-UI');
			group: 'Tests' with: #('Core' 'ui' 'Commander2-Tests' 'Commander2-UI-Tests');
			group: 'migration' with: #('Commander2-V2ReleaseMigrator');
			group: 'default' with: #('Core' 'ui' 'Tests'). ]
]
