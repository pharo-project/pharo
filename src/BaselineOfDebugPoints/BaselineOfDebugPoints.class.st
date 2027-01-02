Class {
	#name : 'BaselineOfDebugPoints',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfDebugPoints',
	#package : 'BaselineOfDebugPoints'
}

{ #category : 'baselines' }
BaselineOfDebugPoints >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Debugging' with: [ spec loads: #( 'Utils' ) ];
			baseline: 'Reflectivity';
			baseline: 'ReflectivityTools' with: [
				spec
					className: #BaselineOfReflectivity;
					loads: #( 'Reflectivity-Tools' ) ];
			baseline: 'MorphicWidgets';
			baseline: 'Slot' with: [ spec loads: #( 'Core' ) ].

		spec
			package: 'DebugPoints'
			with: [ spec requires: #( 'Debugging' 'Reflectivity' 'Slot' ) ];
			package: 'DebugPoints-Tools'
			with: [ spec requires: #( 'DebugPoints' 'ReflectivityTools' 'MorphicWidgets' ) ].

		spec
			package: 'DebugPoints-Tests'
			with: [ spec requires: #( 'DebugPoints' ) ].

		"Groups"
		spec
			group: 'Core' with: #( 'DebugPoints' );
			group: 'Tools' with: #( 'Core' 'DebugPoints-Tools' );
			group: 'Tests' with: #( 'Core' 'DebugPoints-Tests' );
			group: 'default' with: #( 'Tests' ) ]
]
