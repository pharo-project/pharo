"
I load access to the operating system's environment variables (OSEnvironment) and its tests.

Core: System-OSEnvironments.
Tests: System-OSEnvironments-Tests.
"
Class {
	#name : 'BaselineOfOSEnvironments',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfOSEnvironments',
	#package : 'BaselineOfOSEnvironments'
}

{ #category : 'baselines' }
BaselineOfOSEnvironments >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'FFIKernel' with: [
			spec
				repository: (self packageRepositoryURLForSpec: spec);
				loads: #( 'Core' ) ].

		spec
			package: 'System-OSEnvironments' with: [ spec requires: #( 'FFIKernel' ) ];
			package: 'System-OSEnvironments-Tests' with: [ spec requires: #( 'System-OSEnvironments' ) ].

		spec
			group: 'Core' with: #( 'System-OSEnvironments' );
			group: 'Tests' with: #( 'System-OSEnvironments-Tests' ) ]
]
