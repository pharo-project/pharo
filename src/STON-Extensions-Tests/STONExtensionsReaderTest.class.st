"
I test that STON reads the objects that STON-Extensions supports.
"
Class {
	#name : 'STONExtensionsReaderTest',
	#superclass : 'TestCase',
	#category : 'STON-Extensions-Tests',
	#package : 'STON-Extensions-Tests'
}

{ #category : 'private' }
STONExtensionsReaderTest >> materialize: string [
	^ STON reader
		on: string readStream;
		next
]

{ #category : 'tests' }
STONExtensionsReaderTest >> testColor [
	self
		assert: (self materialize: 'Color[#red]')
		equals: Color red.
	self
		assert: (self materialize: 'Color{#red:1.0,#green:0.0,#blue:0.0,#alpha:0.4}')
		equals: (Color red copy setAlpha: 0.4).
	self
		assert: (self materialize: 'Color{#red:1.0,#green:0.061,#blue:0.061,#alpha:1.0}')
		equals: Color red lighter lighter
]

{ #category : 'tests' }
STONExtensionsReaderTest >> testColorBackwardsCompatibility [
	"ensure the older Color representation still works"
	self
		assert: (self materialize: 'Color{#rgb:1072693248}')
		equals: Color red.
	self
		assert: (self materialize: 'Color{#rgb:1072693248}')
		equals: (self materialize: 'Color[#red]')
]

{ #category : 'tests' }
STONExtensionsReaderTest >> testMimeType [
	self
		assert: (self materialize: 'MimeType[''application/json'']')
		equals: ZnMimeType applicationJson.
	self
		assert: (self materialize: 'MimeType[''text/plain;charset=utf-8'']')
		equals: ZnMimeType textPlain
]

{ #category : 'tests' }
STONExtensionsReaderTest >> testURL [
	self
		assert: (self materialize: 'URL[''https://pharo.org/files/pharo.png'']')
		equals: 'https://pharo.org/files/pharo.png' asZnUrl.
	self
		assert: (self materialize: 'URL[''mailto:sven@stfx.eu'']')
		equals: 'mailto:sven@stfx.eu' asZnUrl.
	self
		assert: (self materialize: 'URL[''file:///var/log/system.log'']')
		equals: 'file:///var/log/system.log' asZnUrl.
	self
		assert: (self materialize: 'URL[''scheme://user:password@host:123/var/log/system.log?foo=1&bar#frag'']')
		equals: 'scheme://user:password@host:123/var/log/system.log?foo=1&bar#frag' asZnUrl
]

{ #category : 'tests' }
STONExtensionsReaderTest >> testZnUrlBackwardsCompatibility [
	"We now have URL, make sure we still support the old format"
	self
		assert: (self materialize: 'ZnUrl{#scheme:#https,#host:''pharo.org'',#segments:OrderedCollection[''files'', ''pharo.png'']}')
		equals: 'https://pharo.org/files/pharo.png' asZnUrl.
	self
		assert: (self materialize: 'ZnUrl{#scheme:#file,#segments:OrderedCollection[''tmp'', ''foo.txt'']}')
		equals: 'file:///tmp/foo.txt' asZnUrl
]
