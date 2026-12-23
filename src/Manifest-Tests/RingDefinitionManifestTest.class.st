"
I test how a manifest writes and reads Ring definitions.
"
Class {
	#name : 'RingDefinitionManifestTest',
	#superclass : 'TestCase',
	#category : 'Manifest-Tests-Base',
	#package : 'Manifest-Tests',
	#tag : 'Base'
}

{ #category : 'tests' }
RingDefinitionManifestTest >> testClassArrayStringForManifest [
	| class |
	class := self class.

 	self
		assert: class asRingDefinition arrayStringForManifest
		equals: { #RGClassDefinition . { class name asSymbol } }
]

{ #category : 'tests' }
RingDefinitionManifestTest >> testClassManifestReadOn [
	| class |
	class := self class.

 	self
		assert: (RGClassDefinition manifestReadOn: { class name asSymbol })
		equals: class asRingDefinition
]

{ #category : 'tests' }
RingDefinitionManifestTest >> testMetaclassArrayStringForManifest [
	| class |
	class := self class class.

 	self
		assert: class asRingDefinition arrayStringForManifest
		equals: { #RGMetaclassDefinition . { class name asSymbol . self class name asSymbol } }
]

{ #category : 'tests' }
RingDefinitionManifestTest >> testMetaclassManifestReadOn [
	| class |
	class := self class.

 	self
		assert: (RGMetaclassDefinition manifestReadOn: { class class name asSymbol . class name asSymbol })
		equals: class class asRingDefinition
]

{ #category : 'tests' }
RingDefinitionManifestTest >> testMethodArrayStringForManifest [
	| method |
	method := thisContext method.

 	self
		assert: method asRingDefinition arrayStringForManifest
		equals: { #RGMethodDefinition . { self class name asSymbol . method selector . #false } }
]

{ #category : 'tests' }
RingDefinitionManifestTest >> testMethodManifestReadOn [
	| method |
	method := thisContext method.

 	self
		assert: (RGMethodDefinition manifestReadOn: {
			self class name asSymbol .
			method selector .
			#false })
		equals: method asRingDefinition
]
