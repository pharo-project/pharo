"
I load the package that shows the critiques of Renraku with Spec and NewTools.

I am a separate baseline because Renraku does not need the tools.
"
Class {
	#name : 'BaselineOfQualityAssistantUI',
	#superclass : 'BaselineOf',
	#category : 'BaselineOfQualityAssistantUI',
	#package : 'BaselineOfQualityAssistantUI'
}

{ #category : 'baselines' }
BaselineOfQualityAssistantUI >> baseline: spec [

	<baseline>
	spec for: #common do: [
		spec baseline: 'QualityAssistant' with: [ spec loads: #( 'Core' ) ].
		spec package: 'Renraku-UI' with: [ spec requires: #( 'QualityAssistant' ) ].
		spec
			group: 'Core' with: #( 'Renraku-UI' );
			group: 'default' with: #( 'Core' ) ]
]
