"
I am a full browser that opens no tools when its panes change.
"
Class {
	#name : 'ClyFullBrowserWithoutToolsStub',
	#superclass : 'ClyFullBrowserMorph',
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'navigation' }
ClyFullBrowserWithoutToolsStub >> changeStateOf: aQueryView by: aBlock [

	aBlock value
]

{ #category : 'updating' }
ClyFullBrowserWithoutToolsStub >> itemsChanged [
	"The tools are what would change"

	
]
