"
I test how STON writes the objects that STON-Extensions supports.
"
Class {
	#name : 'STONExtensionsWriterTest',
	#superclass : 'TestCase',
	#category : 'STON-Extensions-Tests',
	#package : 'STON-Extensions-Tests'
}

{ #category : 'private' }
STONExtensionsWriterTest >> serialize: anObject [
	^ String streamContents: [ :stream |
		STON writer
			on: stream;
			nextPut: anObject ]
]

{ #category : 'tests' }
STONExtensionsWriterTest >> testColor [
	self
		assert: (self serialize: Color red)
		equals: 'Color[#red]'.
	self
		assert: (self serialize: (Color red copy setAlpha: 0.4))
		equals: 'Color{#red:1.0,#green:0.0,#blue:0.0,#alpha:0.4}'.
	self
		assert: (self serialize: Color red lighter lighter)
		equals: 'Color{#red:1.0,#green:0.06060606060606061,#blue:0.06060606060606061,#alpha:1.0}'
]

{ #category : 'tests' }
STONExtensionsWriterTest >> testMimeType [
	self
		assert: (self serialize: ZnMimeType applicationJson)
		equals: 'MimeType[''application/json'']'.
	self
		assert: (self serialize: ZnMimeType textPlain)
		equals: 'MimeType[''text/plain;charset=utf-8'']'
]

{ #category : 'tests' }
STONExtensionsWriterTest >> testURL [
	self
		assert: (self serialize: 'https://pharo.org/files/pharo.png' asZnUrl)
		equals: 'URL[''https://pharo.org/files/pharo.png'']'.
	self
		assert: (self serialize: 'mailto:sven@stfx.eu' asZnUrl)
		equals: 'URL[''mailto:sven@stfx.eu'']'.
	self
		assert: (self serialize: 'file:///var/log/system.log' asZnUrl)
		equals: 'URL[''file:///var/log/system.log'']'.
	self
		assert: (self serialize: 'scheme://user:password@host:123/var/log/system.log?foo=1&bar#frag' asZnUrl)
		equals: 'URL[''scheme://user:password@host:123/var/log/system.log?foo=1&bar#frag'']'
]
