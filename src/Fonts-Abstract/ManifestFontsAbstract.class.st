"
I hold `AbstractFont`, the messages that every font understands: its measures, the width of its characters and how to draw them.
I am a separate package so that the packages about texts and fonts can share this class without a dependency on a kind of font.

*Implemented by*: `LogicalFont` in `Fonts-Infrastructure`, `StrikeFont` and `FixedFaceFont` in `Graphics-Fonts`, and `FreeTypeFont` in `FreeType`.
"
Class {
	#name : 'ManifestFontsAbstract',
	#superclass : 'PackageManifest',
	#category : 'Fonts-Abstract-Manifest',
	#package : 'Fonts-Abstract',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestFontsAbstract class >> ruleRefersToClassRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'AbstractFont class' #update: #true)) #'2020-10-23T18:10:25.07485+02:00') )
]
