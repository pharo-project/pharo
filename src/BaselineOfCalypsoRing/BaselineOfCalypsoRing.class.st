"
I load the support of Ring in Calypso: Calypso can browse code that is not installed in the image, described by a Ring model.

I am a separate baseline because neither Calypso nor Ring needs the other.
"
Class {
	#name : 'BaselineOfCalypsoRing',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfCalypsoRing',
	#package : 'BaselineOfCalypsoRing'
}

{ #category : 'baselines' }
BaselineOfCalypsoRing >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec
			baseline: 'Calypso' with: [ spec loads: #( 'SystemBrowser' ) ];
			baseline: 'Ring' with: [ spec loads: #( 'Core' ) ].

		spec package: 'Calypso-Ring' with: [ spec requires: #( 'Calypso' 'Ring' ) ] ]
]
