"
I am the model of a text editor for the tests: the editor searches with the `SystemNavigation` a test gives me.
"
Class {
	#name : 'ClyTextModelStub',
	#superclass : 'Object',
	#instVars : [
		'systemNavigation'
	],
	#category : 'Calypso-SystemTools-QueryBrowser-Tests-Tests',
	#package : 'Calypso-SystemTools-QueryBrowser-Tests',
	#tag : 'Tests'
}

{ #category : 'accessing' }
ClyTextModelStub >> systemNavigation [

	^ systemNavigation
]

{ #category : 'accessing' }
ClyTextModelStub >> systemNavigation: aSystemNavigation [

	systemNavigation := aSystemNavigation
]
