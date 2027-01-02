"
I load the queries of the plugins of Calypso: the tests, the traits, the deprecated methods, etc. I have no user interface.

The plugins that show them in the browsers are in BaselineOfCalypso.
"
Class {
	#name : 'BaselineOfCalypsoPluginQueries',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCalypsoPluginQueries',
	#package : 'BaselineOfCalypsoPluginQueries'
}

{ #category : 'baselines' }
BaselineOfCalypsoPluginQueries >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'CalypsoSystemQueries' with: [ spec loads: #( 'Core' ) ];
			baseline: 'CalypsoSystemQueriesTests' with: [
				spec
					className: 'BaselineOfCalypsoSystemQueries';
					loads: #( 'Tests' ) ];
			baseline: 'DebugPoints' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Reflectivity' with: [ spec loads: #( 'Reflectivity' ) ];
			baseline: 'Traits' with: [ spec loads: #( 'Traits' ) ];
			baseline: 'UnifiedFFI' with: [ spec loads: #( 'minimal' ) ].

		spec
			package: 'Calypso-SystemPlugins-ClassScripts-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-Deprecation-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-Deprecation-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-Deprecation-Queries' ) ];
			package: 'Calypso-SystemPlugins-FFI-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' 'UnifiedFFI' ) ];
			package: 'Calypso-SystemPlugins-FFI-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-FFI-Queries' ) ];
			package: 'Calypso-SystemPlugins-Flags-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-Flags-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-Flags-Queries' ) ];
			package: 'Calypso-SystemPlugins-InheritanceAnalysis-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-InheritanceAnalysis-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-InheritanceAnalysis-Queries' ) ];
			package: 'Calypso-SystemPlugins-Reflectivity-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' 'Reflectivity' ) ];
			package: 'Calypso-SystemPlugins-Reflectivity-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-Reflectivity-Queries' 'DebugPoints' ) ];
			package: 'Calypso-SystemPlugins-SUnit-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-SUnit-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-SUnit-Queries' ) ];
			package: 'Calypso-SystemPlugins-Traits-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' 'Traits' ) ];
			package: 'Calypso-SystemPlugins-Traits-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-Traits-Queries' ) ];
			package: 'Calypso-SystemPlugins-Undeclared-Queries' with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-Undeclared-Queries-Tests' with: [ spec requires: #( 'CalypsoSystemQueriesTests' 'Calypso-SystemPlugins-Undeclared-Queries' ) ].

		spec
			group: 'Core' with:
				#( 'Calypso-SystemPlugins-ClassScripts-Queries'
				   'Calypso-SystemPlugins-Deprecation-Queries'
				   'Calypso-SystemPlugins-FFI-Queries'
				   'Calypso-SystemPlugins-Flags-Queries'
				   'Calypso-SystemPlugins-InheritanceAnalysis-Queries'
				   'Calypso-SystemPlugins-Reflectivity-Queries'
				   'Calypso-SystemPlugins-SUnit-Queries'
				   'Calypso-SystemPlugins-Traits-Queries'
				   'Calypso-SystemPlugins-Undeclared-Queries' );
			group: 'Tests' with:
				#( 'Calypso-SystemPlugins-Deprecation-Queries-Tests'
				   'Calypso-SystemPlugins-FFI-Queries-Tests'
				   'Calypso-SystemPlugins-Flags-Queries-Tests'
				   'Calypso-SystemPlugins-InheritanceAnalysis-Queries-Tests'
				   'Calypso-SystemPlugins-Reflectivity-Queries-Tests'
				   'Calypso-SystemPlugins-SUnit-Queries-Tests'
				   'Calypso-SystemPlugins-Traits-Queries-Tests'
				   'Calypso-SystemPlugins-Undeclared-Queries-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]
]
