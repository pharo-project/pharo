Class {
	#name : 'BaselineOfShout',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfShout',
	#package : 'BaselineOfShout'
}

{ #category : 'baselines' }
BaselineOfShout >> baseline: spec [

	<baseline>

	spec for: #common do: [
		spec
			baseline: 'MorphicWidgets';
			baseline: 'Settings';
			baseline: 'Reflectivity' with: [ spec loads: #( 'Reflectivity-Tools' ) ];
			baseline: 'Kernel' with: [ spec loads: #( 'Kernel-Tests' ) ];
			baseline: 'Compiler' with: [ spec loads: #( 'OpalCompiler-Tests' ) ].
		spec
			package: 'Shout' with: [ spec requires: #( 'MorphicWidgets' 'Settings' ) ];
			package: 'Rubric-Styling' with: [ spec requires: #( 'Shout' ) ];
			"Shout styles the comments of a method with PharoDocComment"
			package: 'PharoDocComment' with: [ spec requires: #( 'Shout' 'Reflectivity' ) ];
			package: 'Shout-Tests' with: [ spec requires: #( 'Shout' 'PharoDocComment' 'Kernel' 'Compiler' ) ];

			group: 'Core' with: #( 'Shout' 'Rubric-Styling' 'PharoDocComment' );
			group: 'Tests' with: #( 'Shout-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]
]
