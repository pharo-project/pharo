"
Fuel is a general-purpose object serialization framework.

See more information in our website:
http://rmod.lille.inria.fr/web/pier/software/Fuel/
"
Class {
	#name : 'BaselineOfFuel',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfFuel',
	#package : 'BaselineOfFuel'
}

{ #category : 'baselines' }
BaselineOfFuel >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Display' with: [ spec loads: #( 'Core' ) ];
			baseline: 'Clap' with: [ spec loads: #( 'Tests' ) ];
			"A trait materialized without its source is recompiled from decompiled code when a class uses it"
			baseline: 'Flashback' with: [ spec loads: #( 'Core' ) ].

		spec
			package: 'Fuel-Core' with: [ spec requires: #( 'Display' ) ];
			package: 'Fuel-Core-Tests' with: [ spec requires: #( 'Core' 'Clap' 'Flashback' ) ].

		spec
			group: 'Core' with: #( 'Fuel-Core' );
			group: 'Tests' with: #( 'Core' 'Fuel-Core-Tests' ) ]

]
