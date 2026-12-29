"
I am a class used to open a link in the default web browser installed on the OS.

I'll delegate the opening to the current OS platform through the platform visitor.
"
Class {
	#name : 'WebBrowser',
	#superclass : 'OSPlatformVisitor',
	#instVars : [
		'url'
	],
	#category : 'WebBrowser-Core-Base',
	#package : 'WebBrowser-Core',
	#tag : 'Base'
}

{ #category : 'examples' }
WebBrowser class >> example [

	self openOn: 'http://pharo.org'
]

{ #category : 'instance creation' }
WebBrowser class >> openOn: anURLOrString [
	"Open the webbrowser on the given URL or String"

	anURLOrString ifNil: [ self error: 'URL cannot be nil' ].

	^ self new
		  url: anURLOrString asString;
		  visit
]

{ #category : 'private' }
WebBrowser >> allowedSchemePrefixes [

	^ #( 'http://' 'https://' 'mailto:' )
]

{ #category : 'private' }
WebBrowser >> commandForMacOS [

	^ 'open ' , (self shellQuote: self validatedUrlString)
]

{ #category : 'private' }
WebBrowser >> commandForUnix [

	^ 'xdg-open ' , (self shellQuote: self validatedUrlString) , ' &'
]

{ #category : 'windows' }
WebBrowser >> shellExecute: lpOperation file: lpFile parameters: lpParameters directory: lpDirectory show: nShowCmd [

	^ self ffiCall: #(
			FFIConstantHandle ShellExecuteA(
     				int 0, "Operation is not associated with a window"
     				String lpOperation,
         			String lpFile,
     				String lpParameters,
     				String lpDirectory,
        			int nShowCmd)) module: #shell32
]

{ #category : 'private' }
WebBrowser >> shellQuote: aString [

	(aString includes: Character null) ifTrue: [
		self error: 'URL cannot contain NUL character' ].
	^ String streamContents: [ :stream |
		stream nextPut: $'.
		aString do: [ :char |
			char = $'
				ifTrue: [
					stream
						nextPut: $';
						nextPut: $\;
						nextPut: $';
						nextPut: $' ]
				ifFalse: [ stream nextPut: char ] ].
		stream nextPut: $' ]
]

{ #category : 'accessing' }
WebBrowser >> url: anObject [
	url := anObject
]

{ #category : 'private' }
WebBrowser >> validatedUrlString [

	| urlString lower hasAllowedScheme |
	url ifNil: [ self error: 'URL cannot be nil' ].
	urlString := url asString.
	urlString isEmpty ifTrue: [ self error: 'URL cannot be empty' ].
	(urlString anySatisfy: [ :ch | ch asInteger < 32 or: [ ch asInteger = 127 ] ])
		ifTrue: [ self error: 'URL cannot contain control characters' ].
	lower := urlString asLowercase.
	hasAllowedScheme := self allowedSchemePrefixes anySatisfy: [ :prefix |
		(lower beginsWith: prefix) and: [ urlString size > prefix size ] ].
	hasAllowedScheme ifFalse: [
		self error: 'Unsupported or unsafe URL scheme' ].
	^ urlString
]

{ #category : 'visiting' }
WebBrowser >> visitMacOS: aPlatform [

	LibC system: self commandForMacOS
]

{ #category : 'visiting' }
WebBrowser >> visitUnix: aPlatform [

	LibC system: self commandForUnix
]

{ #category : 'visiting' }
WebBrowser >> visitWindows: aPlatform [

	^ self
		  shellExecute: 'open'
		  file: self validatedUrlString
		  parameters: ''
		  directory: ''
		  show: 5 "SW_SHOW"
]
