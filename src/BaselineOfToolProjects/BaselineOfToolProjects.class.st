"
I load the model of the projects of an image: a project holds the packages of a baseline.
"
Class {
	#name : 'BaselineOfToolProjects',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfToolProjects',
	#package : 'BaselineOfToolProjects'
}

{ #category : 'baselines' }
BaselineOfToolProjects >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			package: 'Tool-Projects';
			package: 'Tool-Projects-Tests' with: [ spec requires: #( 'Tool-Projects' ) ].

		spec
			group: 'Core' with: #( 'Tool-Projects' );
			group: 'Tests' with: #( 'Tool-Projects-Tests' );
			group: 'default' with: #( 'Core' ) ]
]
