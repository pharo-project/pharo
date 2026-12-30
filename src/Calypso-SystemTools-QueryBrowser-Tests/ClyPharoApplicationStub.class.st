"
I am a Spec application for the tests: I answer the tools of the registry a test gives me, as `StPharoApplication` does with the ones of the image. I cannot inherit from it, because Calypso is loaded before NewTools.
"
Class {
	#name : 'ClyPharoApplicationStub',
	#superclass : 'SpApplication',
	#instVars : [
		'tools'
	],
	#category : 'Calypso-SystemTools-QueryBrowser-Tests-Tests',
	#package : 'Calypso-SystemTools-QueryBrowser-Tests',
	#tag : 'Tests'
}

{ #category : 'accessing' }
ClyPharoApplicationStub >> toolNamed: aName [

	^ tools toolNamed: aName
]

{ #category : 'accessing' }
ClyPharoApplicationStub >> tools: aToolRegistry [

	tools := aToolRegistry
]
