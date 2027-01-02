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
					loads: #( 'Tests' ) ];
			baseline: 'CalypsoPluginQueries' with: [ spec loads: #( 'Core' ) ];
			baseline: 'CalypsoPluginQueriesTests' with: [
				spec
					className: 'BaselineOfCalypsoPluginQueries';
					loads: #( 'Tests' ) ].

		spec
			package: #'Calypso-SystemPlugins-Traits-Browser' with: [
				spec requires: #( #'Calypso-SystemTools-FullBrowser'
						   'CalypsoPluginQueries' ) ];
			package: #'Calypso-SystemPlugins-Critic-Browser' with: [
				spec requires: #( #'Calypso-SystemTools-FullBrowser'
						   #'Calypso-SystemPlugins-Critic-Queries' ) ];
			package: #'Calypso-SystemPlugins-Critic-Queries'
			with: [ spec requires: #( 'CalypsoSystemQueries' ) ];
			package: 'Calypso-SystemPlugins-Critic-Queries-Tests' with: [
				spec requires: #( #'Calypso-SystemPlugins-Critic-Queries'
						   'CalypsoSystemQueriesTests' ) ];
			package: #'Calypso-SystemPlugins-Deprecation-Browser' with: [
				spec requires: #( 'CalypsoPluginQueries'
						   #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-SystemPlugins-FileOut-Queries';
			package: 'Calypso-SystemPlugins-InheritanceAnalysis-Browser'
			with: [
				spec requires:
						#( 'CalypsoPluginQueries'
						   #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-SystemPlugins-MethodDiffTool'
			with: [ spec requires: #( #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-Monticello-Browser'
			with: [ spec requires: #( #'Calypso-SystemTools-FullBrowser' ) ];
			package: #'Calypso-SystemPlugins-Reflectivity-Browser' with: [
				spec requires: #( 'CalypsoPluginQueries'
						   #'Calypso-SystemTools-FullBrowser'
						   #'Calypso-SystemTools-QueryBrowser' ) ];
			package: #'Calypso-SystemPlugins-DebugPoints-Browser' with: [
				spec requires: #( #'Calypso-SystemTools-FullBrowser'
						   #'Calypso-SystemTools-QueryBrowser'
						   'Calypso-SystemPlugins-Reflectivity-Browser'
						   'DebugPoints' ) ];
			package: #'Calypso-SystemPlugins-SUnit-Browser' with: [
				spec requires: #( 'CalypsoPluginQueries'
						   #'Calypso-SystemTools-QueryBrowser' ) ];
			package: 'Calypso-SystemPlugins-SUnit-Browser-Tests' with: [
				spec requires: #( #'Calypso-SystemPlugins-SUnit-Browser'
						   'CalypsoPluginQueriesTests' ) ];
			package: #'Calypso-SystemPlugins-Undeclared-Browser' with: [
				spec requires: #( 'CalypsoPluginQueries'
						   #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-FFI-Browser' with: [
				spec requires: #( 'CalypsoPluginQueries'
						   #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-Flags-Browser' with: [
				spec requires: #( 'CalypsoPluginQueries'
						   #'Calypso-SystemTools-Core' ) ];
			package: #'Calypso-SystemPlugins-ClassScripts-Browser' with: [
				spec requires: #( 'CalypsoPluginQueries'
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
			with: [ spec requires: #( #'Calypso-SystemTools-FullBrowser' 'CalypsoPluginQueriesTests' ) ];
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
				#( 'CalypsoSystemQueries' 'CalypsoPluginQueries'
				   #'Calypso-SystemPlugins-FileOut-Queries' );
			group: 'FullEnvironment'
			with:
				#( 'MinimalEnvironment' #'Calypso-SystemPlugins-Critic-Queries' );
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
				   'CalypsoSystemQueriesTests' 'CalypsoPluginQueriesTests' );
			group: 'Tests'
			with:
				#( 'MinimalEnvironmentTests' #'Calypso-SystemTools-FullBrowser-Tests'
				   #'Calypso-SystemTools-QueryBrowser-Tests'
				   'Calypso-SystemPlugins-SUnit-Browser-Tests'
				   #'Calypso-SystemPlugins-Critic-Queries-Tests'
				   #'Calypso-Browser-Tests' );
			group: 'default'
			with:
				#( 'FullEnvironment' 'SystemBrowser' 'Tests' ) ]
]
