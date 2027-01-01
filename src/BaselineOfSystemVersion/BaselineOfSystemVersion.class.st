Class {
	#name : 'BaselineOfSystemVersion',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfSystemVersion',
	#package : 'BaselineOfSystemVersion'
}

{ #category : 'baselines' }
BaselineOfSystemVersion >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'Kernel' with: [
			spec
				className: 'BaselineOfKernel';
				loads: #( 'Core' 'System-Time' ) ].

		spec baseline: 'ClapCore' with: [
			spec
				className: 'BaselineOfClap';
				loads: #( 'Core' ) ].
		spec baseline: 'ClapTests' with: [
			spec
				className: 'BaselineOfClap';
				loads: #( 'Tests' ) ].
		spec
			baseline: 'SystemSupport' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Regex' with: [ spec loads: #( 'Core' ) ];
			package: 'System-Version' with: [ spec requires: #( 'Kernel' 'ClapCore' 'SystemSupport' ) ];
			package: 'System-Version-Tests' with: [ spec requires: #( 'ClapTests' 'System-Version' 'Regex' ) ].

		spec
			group: 'Core' with: { 'System-Version' };
			group: 'Tests' with: { 'System-Version-Tests' } ]
]
