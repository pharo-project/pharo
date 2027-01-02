"
I load the queries of Calypso over the packages, classes and methods of the system. I have no user interface.
"
Class {
	#name : 'BaselineOfCalypsoSystemQueries',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCalypsoSystemQueries',
	#package : 'BaselineOfCalypsoSystemQueries'
}

{ #category : 'baselines' }
BaselineOfCalypsoSystemQueries >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'CalypsoNavigationModel' with: [ spec loads: #( 'Core' ) ];
			baseline: 'CalypsoNavigationModelTests' with: [
				spec
					className: 'BaselineOfCalypsoNavigationModel';
					loads: #( 'Tests' ) ];
			baseline: 'ClassParser' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Compiler' with: [ spec loads: #( 'UI' ) ];
			baseline: 'Refactoring' with: [ spec loads: #( 'Refactoring-Environment' ) ];
			baseline: 'Reflectivity' with: [ spec loads: #( 'Reflectivity' ) ];
			baseline: 'SortFunctions' with: [ spec loads: #( 'Core' ) ];
			baseline: 'ToolProjects' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Traits' with: [ spec loads: #( 'Traits' ) ].

		spec
			package: 'Calypso-SystemQueries' with: [
				spec requires: #( 'CalypsoNavigationModel' 'ClassParser' 'Compiler' 'Refactoring' 'Reflectivity' 'SortFunctions' 'ToolProjects' 'Traits' ) ];
			package: 'Calypso-SystemQueries-Tests-PWithSingleClass';
			package: 'Calypso-SystemQueries-Tests-PExtendedByP1' with: [ spec requires: #( 'Calypso-SystemQueries-Tests-PWithSingleClass' ) ];
			package: 'Calypso-SystemQueries-Tests-P1WithHierarchy' with: [ spec requires: #( 'Calypso-SystemQueries-Tests-PExtendedByP1' ) ];
			package: 'Calypso-SystemQueries-Tests-P2WithSubclassFromP1' with: [ spec requires: #( 'Calypso-SystemQueries-Tests-P1WithHierarchy' ) ];
			package: 'Calypso-SystemQueries-Tests-P3WithSubclassFromP2' with: [ spec requires: #( 'Calypso-SystemQueries-Tests-P2WithSubclassFromP1' ) ];
			package: 'Calypso-SystemQueries-Tests-PExtendedByP5';
			package: 'Calypso-SystemQueries-Tests-P5WithTags' with: [ spec requires: #( 'Calypso-SystemQueries-Tests-PExtendedByP5' ) ];
			package: 'Calypso-SystemPlugins-Traits-Queries-Tests-PWithTraits' with: [ spec requires: #( 'Traits' ) ];
			package: 'Calypso-SystemPlugins-Traits-Queries-Tests-PExtendingTrait' with: [
				spec requires: #( 'Calypso-SystemPlugins-Traits-Queries-Tests-PWithTraits' ) ];
			package: 'Calypso-SystemQueries-Tests' with: [
				spec requires:
						#( 'CalypsoNavigationModelTests' 'Calypso-SystemQueries' 'Calypso-SystemQueries-Tests-P3WithSubclassFromP2'
						   'Calypso-SystemQueries-Tests-P5WithTags' 'Calypso-SystemPlugins-Traits-Queries-Tests-PExtendingTrait' ) ].

		spec
			group: 'Core' with: #( 'Calypso-SystemQueries' );
			group: 'Tests' with: #( 'Calypso-SystemQueries-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]
]
