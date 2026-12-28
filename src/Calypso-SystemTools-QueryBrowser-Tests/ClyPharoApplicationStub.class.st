"
I am a Pharo application for the tests: I answer the tools of the registry a test gives me, not the ones of the image.
"
Class {
	#name : 'ClyPharoApplicationStub',
	#superclass : 'StPharoApplication',
	#instVars : [
		'tools'
	],
	#category : 'Calypso-SystemTools-QueryBrowser-Tests-Tests',
	#package : 'Calypso-SystemTools-QueryBrowser-Tests',
	#tag : 'Tests'
}

{ #category : 'accessing' }
ClyPharoApplicationStub >> tools [

	^ tools
]

{ #category : 'accessing' }
ClyPharoApplicationStub >> tools: aToolRegistry [

	tools := aToolRegistry
]
