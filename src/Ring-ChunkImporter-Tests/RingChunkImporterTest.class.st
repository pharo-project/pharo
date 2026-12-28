"
I test the reading of filed out definitions by RingChunkImporter.
"
Class {
	#name : 'RingChunkImporterTest',
	#superclass : 'TestCase',
	#category : 'Ring-ChunkImporter-Tests',
	#package : 'Ring-ChunkImporter-Tests'
}

{ #category : 'tests' }
RingChunkImporterTest >> testFluidClassDefinition [

	| importer class |
	importer := RingChunkImporter fromStream: '(Object << #SomeClass
	slots: { #x };
	tag: ''SomeTag'';
	package: ''SomePackage'') install!

(Object class << SomeClass class
	slots: { #y }) install!' readStream.

	self assertEmpty: importer doIts.
	class := importer classes first.
	self assert: class name equals: #SomeClass.
	self assert: class superclassName equals: #Object.
	self assert: class package name equals: #SomePackage.
	self assert: class packageTag equals: 'SomeTag'.
	self assert: (class definitionSource beginsWith: '(Object << #SomeClass').
	self assert: (class classSide definitionSource beginsWith: '(Object class << SomeClass class')
]

{ #category : 'tests' }
RingChunkImporterTest >> testFluidTraitDefinition [

	| importer trait |
	importer := RingChunkImporter fromStream: '(Trait << #TSomeTrait
	package: ''SomePackage'') install!

(Trait << TSomeTrait classTrait) install!' readStream.

	self assertEmpty: importer doIts.
	trait := importer classes first.
	self assert: trait isTrait.
	self assert: trait name equals: #TSomeTrait.
	self assert: trait package name equals: #SomePackage.
	self assert: trait packageTag isNil.
	self assert: trait hasDefinitionSource.
	self assert: trait classSide hasDefinitionSource
]
