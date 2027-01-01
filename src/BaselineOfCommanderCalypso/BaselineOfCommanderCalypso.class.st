"
I load the package that lets Calypso use the commands declared with class annotations, as Commander did.

I am a separate baseline because neither Calypso nor Commander needs it. I am deprecated, as Commander and ClassAnnotation are.
"
Class {
	#name : 'BaselineOfCommanderCalypso',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCommanderCalypso',
	#package : 'BaselineOfCommanderCalypso'
}

{ #category : 'baselines' }
BaselineOfCommanderCalypso >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Calypso' with: [ spec loads: #( 'SystemBrowser' ) ];
			baseline: 'ClassAnnotation' with: [ spec loads: #( 'Core' ) ];
			baseline: 'SystemCommands'.

		spec
			package: 'Commander-Calypso-Compatibility'
			with: [ spec requires: #( 'Calypso' 'ClassAnnotation' ) ];
			package: 'Commander-Calypso-Compatibility-Tests'
			with: [ spec requires: #( 'Commander-Calypso-Compatibility' 'SystemCommands' ) ].

		spec
			group: 'Core' with: #( 'Commander-Calypso-Compatibility' );
			group: 'Tests' with: #( 'Commander-Calypso-Compatibility-Tests' );
			group: 'default' with: #( 'Core' 'Tests' ) ]
]
