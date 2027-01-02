Class {
	#name : 'BaselineOfCalypsoNavigationModel',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCalypsoNavigationModel',
	#package : 'BaselineOfCalypsoNavigationModel'
}

{ #category : 'baselines' }
BaselineOfCalypsoNavigationModel >> baseline: spec [
	<baseline>
	spec for: #common do: [ 
		spec
			baseline: 'Refactoring' with: [ spec loads: #( 'Refactoring-Environment' ) ];
			baseline: 'Regex' with: [ spec loads: #( 'Core' ) ];
			baseline: 'SortFunctions' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Traits' with: [ spec loads: #( 'Kernel-Traits' ) ].
		spec
			package: #'Calypso-NavigationModel'
				with: [ spec requires: #( 'Refactoring' 'Regex' 'SortFunctions' 'Traits' ) ];
			package: #'Calypso-NavigationModel-Tests'
				with: [ spec requires: #( #'Calypso-NavigationModel' ) ].

	spec 
		group: 'default' with: #( 'Core' 'Tests' );
		group: 'Core' with: #('Calypso-NavigationModel');
		group: 'Tests' with: #('Core' 'Calypso-NavigationModel-Tests') ]
]
