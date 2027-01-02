"
I test that STON writes and reads back the objects that STON-Extensions supports.
"
Class {
	#name : 'STONExtensionsWriteReadTest',
	#superclass : 'TestCase',
	#category : 'STON-Extensions-Tests',
	#package : 'STON-Extensions-Tests'
}

{ #category : 'private' }
STONExtensionsWriteReadTest >> serializeAndMaterialize: object [
	"Write the object in all the formats, and read it back"

	{ STON writer. STON writer prettyPrint: true; yourself. STON writer asciiOnly: true; yourself } do: [ :writer |
		| serialization |
		serialization := String streamContents: [ :stream |
			                 writer
				                 on: stream;
				                 nextPut: object ].
		self assert: (STON reader on: serialization readStream; next) equals: object.
		self
			assert: (STON reader on: (STONCStyleCommentsSkipStream on: ('/* a comment */' , serialization) readStream); next)
			equals: object ]
]

{ #category : 'tests' }
STONExtensionsWriteReadTest >> testColors [
	| colors |
	colors := STON listClass withAll: {
		Color red.
		Color red copy setAlpha: 0.4.
		Color red lighter lighter }.
	self serializeAndMaterialize: colors
]

{ #category : 'tests' }
STONExtensionsWriteReadTest >> testMimeTypes [
	| mimeTypes |
	mimeTypes := STON listClass withAll: {
		ZnMimeType applicationJson.
		ZnMimeType textPlain }.
	self serializeAndMaterialize: mimeTypes
]

{ #category : 'tests' }
STONExtensionsWriteReadTest >> testSharedColors [
	| color1 color2 colors |
	color1 := Color r: 0.25 g: 0.5 b: 0.75 alpha: 0.4.
	color2 := Color red.
	colors := STON listClass withAll: { color1. color2. color2 }.
	self serializeAndMaterialize: colors
]

{ #category : 'tests' }
STONExtensionsWriteReadTest >> testSortedCollections [
	| collections |
	collections := STON listClass withAll: {
		#(5 3 7 2 1 4 10 9 8 6) asSortedCollection: #yourself ascending.
		#(5 3 7 2 1 4 10 9 8 6) asSortedCollection: #yourself descending.
		#('****' '*' '*****' '**' '***') asSortedCollection: #size ascending.
		#('****' '*' '*****' '**' '***') asSortedCollection: #size descending.
		#(5 3 7 2 1 4 10 nil 9 8 6) asSortedCollection: #yourself ascending undefinedFirst.
		#(5 3 7 2 1 4 10 nil 9 8 6) asSortedCollection: #yourself ascending reversed undefinedLast }.
	self serializeAndMaterialize: collections
]

{ #category : 'tests' }
STONExtensionsWriteReadTest >> testTextAndRunArray [
	| texts |
	texts := {
		'Text!' asText.
		(Text string: 'I am bold' attribute: TextEmphasis bold), ' and I am normal text'.
		Text new }.
	self serializeAndMaterialize: texts
]

{ #category : 'tests' }
STONExtensionsWriteReadTest >> testURLs [
	| urls |
	urls := STON listClass withAll: {
		'https://pharo.org/files/pharo.png' asZnUrl.
		'mailto:sven@stfx.eu' asZnUrl.
		'file:///var/log/system.log' asZnUrl.
		'scheme://user:password@host:123/var/log/system.log?foo=1&bar#frag' asZnUrl }.
	self serializeAndMaterialize: urls
]
