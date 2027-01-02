"
I am a SystemNavigation for the tests: I use the tools of the registry a test gives me, not the ones of the image.
"
Class {
	#name : 'SystemNavigationStub',
	#superclass : 'SystemNavigation',
	#instVars : [
		'tools'
	],
	#category : 'Tools-Tests-Base',
	#package : 'Tools-Tests',
	#tag : 'Base'
}

{ #category : 'accessing' }
SystemNavigationStub >> tools [

	^ tools
]

{ #category : 'accessing' }
SystemNavigationStub >> tools: aToolRegistry [

	tools := aToolRegistry
]
