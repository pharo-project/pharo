Class {
	#name : 'BaselineOfCalypso',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCalypso',
	#package : 'BaselineOfCalypso'
}

{ #category : 'baselines' }
BaselineOfCalypso >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'SystemCommands';
			baseline: 'DebugPoints' with: [ spec loads: #( 'Tools' ) ];
			baseline: 'CalypsoNavigationModel';
			baseline: 'CalypsoSystemQueries' with: [ spec loads: #( 'Core' ) ];
			baseline: 'CalypsoSystemQueriesTests' with: [
				spec
					className: 'BaselineOfCalypsoSystemQueries';
					loads: #( 'Tests' ) ].

		spec
			package: #'Calypso-SystemPlugins-Traits-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-Traits-Queries-Tests' with: [
				spec requires: #( #'Calypso-SystemPlugins-Traits-Queries'
						   'CalypsoSystemQueriesTests' ) ];
			package: #'Calypso-SystemPlugins-Traits-Browser' with: [
				spec requires: #( #'Calypso-SystemTools-FullBrowser'
						   #'Calypso-SystemPlugins-Traits-Queries' ) ];
			package: #'Calypso-SystemPlugins-Critic-Browser' with: [
				spec requires: #( #'Calypso-SystemTools-FullBrowser'
						   #'Calypso-SystemPlugins-Critic-Queries' ) ];
			package: #'Calypso-SystemPlugins-Critic-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-Critic-Queries-Tests' with: [
				spec requires: #( #'Calypso-SystemPlugins-Critic-Queries'
						   'CalypsoSystemQueriesTests' ) ];
			package: #'Calypso-SystemPlugins-Deprecation-Browser' with: [
				spec requires: #( #'Calypso-SystemPlugins-Deprecation-Queries'
						   #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-SystemPlugins-Deprecation-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: #'Calypso-SystemPlugins-Deprecation-Queries-Tests'
			with: [
				spec requires: #( #'Calypso-SystemPlugins-Deprecation-Queries' ) ];
			package: #'Calypso-SystemPlugins-FileOut-Queries';
			package: 'Calypso-SystemPlugins-InheritanceAnalysis-Browser'
			with: [
				spec requires:
						#( 'Calypso-SystemPlugins-InheritanceAnalysis-Queries'
						   #'Calypso-SystemTools-FullBrowser' ) ];
			package: 'Calypso-SystemPlugins-InheritanceAnalysis-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-InheritanceAnalysis-Queries-Tests'
			with: [
				spec requires:
						#( 'Calypso-SystemPlugins-InheritanceAnalysis-Queries' ) ];
			package: #'Calypso-SystemPlugins-MethodDiffTool'
			with: [ spec requires: #( #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-Monticello-Browser'
			with: [ spec requires: #( #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-SystemPlugins-Reflectivity-Browser' with: [
				spec requires: #( #'Calypso-SystemPlugins-Reflectivity-Queries'
						   #'Calypso-SystemTools-FullBrowser'
						   #'Calypso-SystemTools-QueryBrowser' ) ];
			package: #'Calypso-SystemPlugins-DebugPoints-Browser' with: [
				spec requires: #( #'Calypso-SystemTools-FullBrowser'
						   #'Calypso-SystemTools-QueryBrowser'
						   'Calypso-SystemPlugins-Reflectivity-Browser'
						   'DebugPoints' ) ];
			package: #'Calypso-SystemPlugins-Reflectivity-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: #'Calypso-SystemPlugins-Reflectivity-Queries-Tests'
			with: [
				spec requires:
						#( 'CalypsoSystemQueriesTests' #'Calypso-SystemPlugins-Reflectivity-Queries' ) ];
			package: #'Calypso-SystemPlugins-SUnit-Browser' with: [
				spec requires: #( #'Calypso-SystemPlugins-SUnit-Queries'
						   #'Calypso-SystemTools-QueryBrowser' ) ];
			package: #'Calypso-SystemPlugins-SUnit-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: #'Calypso-SystemPlugins-SUnit-Queries-Tests' with: [
				spec requires:
						#( 'CalypsoSystemQueriesTests' #'Calypso-SystemPlugins-SUnit-Queries'
						   #'Calypso-SystemPlugins-SUnit-Browser' ) ];
			package: #'Calypso-SystemPlugins-Undeclared-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: #'Calypso-SystemPlugins-Undeclared-Queries-Tests'
			with: [
				spec requires:
						#( 'CalypsoSystemQueriesTests' #'Calypso-SystemPlugins-Undeclared-Queries' ) ];
			package: #'Calypso-SystemPlugins-Undeclared-Browser' with: [
				spec requires: #( #'Calypso-SystemPlugins-Undeclared-Queries'
						   #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-FFI-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: #'Calypso-SystemPlugins-FFI-Queries-Tests' with: [
				spec requires:
						#( 'CalypsoSystemQueriesTests' #'Calypso-SystemPlugins-FFI-Queries' ) ];
			package: #'Calypso-SystemPlugins-FFI-Browser' with: [
				spec requires: #( #'Calypso-SystemPlugins-FFI-Queries'
						   #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-Flags-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: #'Calypso-SystemPlugins-Flags-Queries-Tests' with: [
				spec requires:
						#( 'CalypsoSystemQueriesTests' #'Calypso-SystemPlugins-Flags-Queries' ) ];
			package: #'Calypso-SystemPlugins-Flags-Browser' with: [
				spec requires: #( #'Calypso-SystemPlugins-Flags-Queries'
						   #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-ClassScripts-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: #'Calypso-SystemPlugins-ClassScripts-Browser' with: [
				spec requires: #( #'Calypso-SystemPlugins-ClassScripts-Queries'
						   #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-DependencyAnalyser-Browser'
			with: [ spec requires: #( #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-Browser' with: [
				spec requires: #( 'CalypsoNavigationModel'
					   'SystemCommands' 'CalypsoSystemQueries' ) ];
			package: #'Calypso-Browser-Tests'
			with: [ spec requires: #( #'Calypso-Browser' ) ];
			package: #'Calypso-SystemTools-Core' with: [
				spec requires:
						#( 'CalypsoSystemQueries' #'Calypso-Browser'
						   'SystemCommands' ) ];
			package: #'Calypso-SystemTools-FullBrowser'
			with: [ spec requires: #( #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemTools-FullBrowser-Tests'
			with: [ spec requires: #( #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-SystemTools-QueryBrowser'
			with: [ spec requires: #( #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-SystemTools-QueryBrowser-Tests' with: [
				spec requires: #( #'Calypso-SystemTools-QueryBrowser'
						   #'Calypso-SystemTools-FullBrowser-Tests' ) ].

		spec
			group: 'CoreEnvironment' with: #( #'CalypsoNavigationModel' );
			group: 'CoreBrowser' with: #( #'Calypso-Browser' );
			group: 'MinimalEnvironment'
			with:
				#( 'CalypsoSystemQueries' #'Calypso-SystemPlugins-Traits-Queries'
				   #'Calypso-SystemPlugins-SUnit-Queries'
				   'Calypso-SystemPlugins-InheritanceAnalysis-Queries'
				   #'Calypso-SystemPlugins-FileOut-Queries'
				   #'Calypso-SystemPlugins-Deprecation-Queries'
				   #'Calypso-SystemPlugins-Undeclared-Queries'
				   #'Calypso-SystemPlugins-FFI-Queries'
				   #'Calypso-SystemPlugins-Flags-Queries'
				   #'Calypso-SystemPlugins-ClassScripts-Queries' );
			group: 'FullEnvironment'
			with:
				#( 'MinimalEnvironment' #'Calypso-SystemPlugins-Reflectivity-Queries'
				   #'Calypso-SystemPlugins-Critic-Queries' );
			group: 'SystemBrowser'
			with: #( #'Calypso-SystemTools-FullBrowser'
				   #'Calypso-SystemTools-QueryBrowser'
				   #'Calypso-SystemPlugins-Traits-Browser'
				   #'Calypso-SystemPlugins-SUnit-Browser'
				   #'Calypso-SystemPlugins-Critic-Browser'
				   'Calypso-SystemPlugins-InheritanceAnalysis-Browser'
				   #'Calypso-SystemPlugins-MethodDiffTool'
				   #'Calypso-SystemPlugins-Deprecation-Browser'
				   #'Calypso-SystemPlugins-Reflectivity-Browser'
				   #'Calypso-SystemPlugins-DebugPoints-Browser'
				   #'Calypso-SystemPlugins-Undeclared-Browser'
				   #'Calypso-SystemPlugins-FFI-Browser'
				   #'Calypso-SystemPlugins-Flags-Browser'
				   #'Calypso-SystemPlugins-ClassScripts-Browser'
				   #'Calypso-SystemPlugins-DependencyAnalyser-Browser' );
			group: 'IcebergSupport'
			with: #( #'Calypso-SystemPlugins-Monticello-Browser' );
			group: 'MinimalEnvironmentTests'
			with:
				#( 'CalypsoNavigationModel'
				   'CalypsoSystemQueriesTests' #'Calypso-SystemPlugins-Traits-Queries-Tests'
				   'Calypso-SystemPlugins-InheritanceAnalysis-Queries-Tests'
				   #'Calypso-SystemPlugins-Deprecation-Queries-Tests'
				   #'Calypso-SystemPlugins-SUnit-Queries-Tests'
				   #'Calypso-SystemPlugins-Undeclared-Queries-Tests'
				   #'Calypso-SystemPlugins-FFI-Queries-Tests'
				   #'Calypso-SystemPlugins-Flags-Queries-Tests' );
			group: 'Tests'
			with:
				#( 'MinimalEnvironmentTests' #'Calypso-SystemTools-FullBrowser-Tests'
				   #'Calypso-SystemTools-QueryBrowser-Tests'
				   #'Calypso-SystemPlugins-Reflectivity-Queries-Tests'
				   #'Calypso-SystemPlugins-Critic-Queries-Tests'
				   #'Calypso-Browser-Tests' );
			group: 'default'
			with:
				#( 'FullEnvironment' 'SystemBrowser' 'Tests' ) ]
]
