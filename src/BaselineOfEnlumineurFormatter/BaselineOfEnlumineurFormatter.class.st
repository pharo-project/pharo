"
Metacello new
  baseline: 'EnlumineurFormatter';
  repository: 'github://Ducasse/enlumineur/src';
  load: 'Tests'.
"
Class {
	#name : 'BaselineOfEnlumineurFormatter',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfEnlumineurFormatter',
	#package : 'BaselineOfEnlumineurFormatter'
}

{ #category : 'baselines' }
BaselineOfEnlumineurFormatter >> baseline: spec [
	<baseline>

	spec for: #pharo do: [
		"The tests format the code snippets of the compiler's tests"
		spec baseline: 'CompilerTests' with: [
			spec
				className: 'BaselineOfCompiler';
				loads: #( 'AST-Core-Tests' ) ].

		spec 
			package: 'EnlumineurFormatter';
			package: 'EnlumineurFormatter-Tests' with: [ spec requires: #( 'EnlumineurFormatter' 'CompilerTests' ) ].
		
		spec
			group: 'Core' with: #('EnlumineurFormatter');
			group: 'Tests' with: #('Core' 'EnlumineurFormatter-Tests');
			group: 'All' with: #('Core' 'Tests')
		
		]
]
