"
I load the core of the system settings: declaring settings, and storing and loading them.
The CI loads me alone to check that the settings core declares all its dependencies.
"
Class {
	#name : 'BaselineOfSettings',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSettings',
	#package : 'BaselineOfSettings'
}

{ #category : 'baselines' }
BaselineOfSettings >> baseline: spec [

	<baseline>
	spec for: #common do: [
		"Settings show icons and translated labels, and open debuggers on errors"
		spec baseline: 'MorphicWidgets'.
		spec baseline: 'Fonts' with: [ spec loads: #( 'Core' ) ].
		spec baseline: 'Network' with: [ spec loads: #( 'Core' ) ].
		"System-Identification stores the computer identifier with Fuel"
		spec baseline: 'Fuel' with: [ spec loads: #( 'Core' ) ].

		spec package: 'System-Identification' with: [ spec requires: #( 'Fuel' ) ].
		spec package: 'PragmaCollector'.
		spec package: 'System-Settings-Core' with: [
			spec requires: #( 'System-Identification' 'PragmaCollector' 'MorphicWidgets' 'Fonts' 'Network' ) ].

		spec package: 'System-Settings-Tests' with: [ spec requires: #( 'System-Settings-Core' ) ].

		spec
			group: 'default' with: #( 'System-Settings-Core' );
			group: 'Tests' with: #( 'default' 'System-Settings-Tests' ) ]
]
