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
	sharedVariables: { #Shared };
	sharedPools: { SomePool };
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
	self assert: class instanceVariables asArray equals: #( 'x' ).
	self assert: class classVariables asArray equals: #( 'Shared' ).
	self assert: class sharedPools asArray equals: #( 'SomePool' ).
	self assert: class classSide instanceVariables asArray equals: #( 'y' ).
	self assert: (class definitionSource beginsWith: '(Object << #SomeClass').
	self assert: (class classSide definitionSource beginsWith: '(Object class << SomeClass class')
]

{ #category : 'tests' }
RingChunkImporterTest >> testFluidClassDefinitionWithTagAfterPackage [

	| class |
	class := (RingChunkImporter fromStream: '(Object << #SomeClass
	package: ''SomePackage'';
	tag: ''SomeTag'') install!' readStream) classes first.

	self assert: class package name equals: #SomePackage.
	self assert: class packageTag equals: 'SomeTag'
]

{ #category : 'tests' }
RingChunkImporterTest >> testFluidClassDefinitionWithoutPackage [

	| class |
	class := (RingChunkImporter fromStream: '(Object << #SomeClass) install!' readStream) classes first.

	self assert: class name equals: #SomeClass.
	self assert: class superclassName equals: #Object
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

{ #category : 'tests' }
RingChunkImporterTest >> testFluidTraitDefinitionKeepsWhatIsKnown [
	"A fileout can define a trait again after its methods"

	| importer |
	importer := RingChunkImporter fromStream: '(Trait << #TSomeTrait
	package: ''SomePackage'') install!

!TSomeTrait methodsFor: ''zork''!
zork
	^ 1! !

(Trait << #TSomeTrait
	tag: ''SomeTag'';
	package: ''SomePackage'') install!' readStream.

	self assert: importer classes size equals: 1.
	self assert: (importer classes first includesSelector: #zork).
	self assert: importer classes first packageTag equals: 'SomeTag'
]
