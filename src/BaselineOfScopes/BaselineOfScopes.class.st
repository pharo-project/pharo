"
I load the scopes: the sets of classes and packages that the user defines, and the manager that keeps them. The refactorings, the browsers and the tools use them to limit what they work on.

The editor of the scopes is in NewTools.
"
Class {
	#name : 'BaselineOfScopes',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfScopes',
	#package : 'BaselineOfScopes'
}

{ #category : 'baselines' }
BaselineOfScopes >> baseline: spec [

	<baseline>
	spec for: #common do: [
			"A scope is an environment of the refactoring engine"
			spec baseline: 'Refactoring' with: [ spec loads: #( 'Core' ) ].

			spec
				package: 'Scopes' with: [ spec requires: #( 'Refactoring' ) ];
				package: 'Scopes-Resources-A-Tests';
				package: 'Scopes-Resources-B-Tests';
				package: 'Scopes-Resources-C-Tests' with: [ spec requires: #( 'Scopes-Resources-A-Tests' ) ];
				package: 'Scopes-Tests'
				with: [ spec requires: #( 'Scopes' 'Scopes-Resources-A-Tests' 'Scopes-Resources-B-Tests' 'Scopes-Resources-C-Tests' ) ].

			spec
				group: 'Core' with: #( 'Scopes' );
				group: 'Tests' with: #( 'Scopes-Tests' );
				group: 'default' with: #( 'Core' ) ]
]
