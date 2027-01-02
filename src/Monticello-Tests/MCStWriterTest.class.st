Class {
	#name : 'MCStWriterTest',
	#superclass : 'MCTestCase',
	#instVars : [
		'stream',
		'writer'
	],
	#category : 'Monticello-Tests-IO',
	#package : 'Monticello-Tests',
	#tag : 'IO'
}

{ #category : 'asserting' }
MCStWriterTest >> assertAllChunksAreWellFormed [

	stream := self newChunkReader.
	self assertChunkIsWellFormed: stream next
]

{ #category : 'asserting' }
MCStWriterTest >> assertChunkIsWellFormed: chunk [
	self class compiler
		source: chunk;
		class: UndefinedObject;
		isScripting: true;
		compileOrFail
]

{ #category : 'asserting' }
MCStWriterTest >> assertContentsOf: strm match: expected [
	| actual |
	actual := strm contents.
	self assert: actual size equals: expected size.
	actual with: expected do: [ :a :e | self assert: a equals: e ]
]

{ #category : 'asserting' }
MCStWriterTest >> assertMethodChunkIsWellFormed: chunk [
	self class compiler
		source: chunk;
		class: UndefinedObject;
		compileOrFail.
	
]

{ #category : 'data' }
MCStWriterTest >> expectedClassDefinitionA [

	^ '
MCMock subclass: #MCMockClassA
	instanceVariableNames: ''ivar''
	classVariableNames: ''CVar InitializationOrder''
	poolDictionaries: ''''
	category: ''MonticelloMocks''!

!MCMockClassA commentStamp: ''' , self mockClassA commentStamp , ''' prior: 0!
This is a mock class. The Monticello tests manipulated it to simulate a developer modifying code in the image.!
'
]

{ #category : 'data' }
MCStWriterTest >> expectedClassDefinitionB [

	^ '
MCMock subclass: #MCMockClassB
	instanceVariableNames: ''ivarb''
	classVariableNames: ''CVar''
	poolDictionaries: ''MCMockAPoolDictionary''
	category: ''MonticelloMocks''!

MCMockClassB class
	instanceVariableNames: ''ciVar''!

!MCMockClassB commentStamp: ''' , self mockClassB commentStamp , ''' prior: 0!
This comment has a bang!! Bang!! Bang!!!
'
]

{ #category : 'data' }
MCStWriterTest >> expectedClassMethodDefinition [

	^ '\s*!MCMockClassA class methodsFor\: ''as yet unclassified'' ' , self stampRegex , '!\s*one\s*\^ 1! !\s*'.
]

{ #category : 'testing' }
MCStWriterTest >> expectedInitializerA [
	^ 'MCMockClassA initialize'
]

{ #category : 'testing' }
MCStWriterTest >> expectedInitializerASubclass [
	^ 'MCMockASubclass initialize'
]

{ #category : 'data' }
MCStWriterTest >> expectedMethodDefinition [
	^ '\s*!MCMockClassA methodsFor\: ''numeric'' ' , self stampRegex , '!\s*one\s*\^ 1! !\s*'
]

{ #category : 'data' }
MCStWriterTest >> expectedMethodDefinitionWithBangs [
	^ '
!MCStWriterTest methodsFor: ''testing'' stamp: ''''!
methodWithBangs
	^ ''
	^ ReadStream on: 
''''MCRevisionInfo packageName: ''''MonticelloCompatibilityTest''''!!!!
MCOrganizationDeclaration categories: 
  #(
  ''''MonticelloMocks'''')!!!!

MCClassDeclaration
  name: #MCMockClassD
  superclassName: #Object
  category: #''''MonticelloMocks''''
  instVarNames: #()
  comment: ''''''''!!!!

MCMethodDeclaration className: #MCMockClassD selector: #one category: #''''as yet unclassified'''' timeStamp: ''''2025-04-25T17:47:11.690218+02:00'''' source: 
''''one
	^ 1''''!!!!
''''
''
! !
'
]

{ #category : 'testing' }
MCStWriterTest >> methodWithBangs [
	^ '
	^ ReadStream on: 
''MCRevisionInfo packageName: ''MonticelloCompatibilityTest''!!
MCOrganizationDeclaration categories: 
  #(
  ''MonticelloMocks'')!!

MCClassDeclaration
  name: #MCMockClassD
  superclassName: #Object
  category: #''MonticelloMocks''
  instVarNames: #()
  comment: ''''!!

MCMethodDeclaration className: #MCMockClassD selector: #one category: #''as yet unclassified'' timeStamp: ''2025-04-25T17:47:11.690218+02:00'' source: 
''one
	^ 1''!!
''
'

]

{ #category : 'testing' }
MCStWriterTest >> newChunkReader [

	^ ChunkReadStream on: stream contents readStream
]

{ #category : 'running' }
MCStWriterTest >> setUp [
	super setUp.
	stream := String new writeStream.
	writer := MCStWriter on: stream.

]

{ #category : 'data' }
MCStWriterTest >> stampRegex [
	"to match stamps like:
	 	stamp: '2025-08-13T13:33:59.50038+00:00'
	A stamp is a printed DateAndTime: its fraction of a second loses its trailing zeros, and the whole fraction when it is zero."

	^ 'stamp\: ''\d{4}-\d{2}-\d{2}T\d{2}\:\d{2}\:\d{2}(\.\d+)?[+-]\d{2}\:\d{2}'''
]

{ #category : 'tests' }
MCStWriterTest >> testClassDefinitionA [

	writer visitClassDefinition: self mockClassA asClassDefinition.
	self assert: stream contents equals: self expectedClassDefinitionA.
	self assertContentsOf: stream match: self expectedClassDefinitionA.
	stream := self newChunkReader.
	2 timesRepeat: [ self assertChunkIsWellFormed: stream next ]
]

{ #category : 'tests' }
MCStWriterTest >> testClassDefinitionB [

	writer visitClassDefinition: self mockClassB asClassDefinition.
	self assert: stream contents equals: self expectedClassDefinitionB.
	self assertContentsOf: stream match: self expectedClassDefinitionB
]

{ #category : 'tests' }
MCStWriterTest >> testClassMethodDefinition [

	| definition |
	definition := (RGMethodDefinition realClass: self mockClassA class selector: #one) asMCMethodDefinition.
	"A method loaded from Tonel has no stamp"
	definition timeStamp: '2026-11-28T22:48:19.248897+01:00'.
	writer visitMethodDefinition: definition.
	self
		assert: (stream contents matchesRegex: self expectedClassMethodDefinition)
		description: 'Wrong content generated by the MCStWriter. Got: ' , stream contents.

	stream := self newChunkReader.

	self assertEmpty: stream next.
	self assertChunkIsWellFormed: stream next.
	self assertMethodChunkIsWellFormed: stream next.
	self assertEmpty: stream next
]

{ #category : 'tests' }
MCStWriterTest >> testInitializerDefinition [

	| chunk lastChunk penultChunk |
	writer writeSnapshot: self mockSnapshot.
	stream := self newChunkReader.

	[ stream atEnd ] whileFalse: [
			chunk := stream next.
			chunk isAllSeparators ifFalse: [
					penultChunk := lastChunk.
					lastChunk := chunk ] ].
	self assertContentsOf: penultChunk readStream match: self expectedInitializerA.
	self assertContentsOf: lastChunk readStream match: self expectedInitializerASubclass
]

{ #category : 'tests' }
MCStWriterTest >> testInitializerOfAnAliasIsWritten [
	"An alias is a name of the environment bound to a class with another name, like a deprecated class name. The writer must still write the initializer of a class definition with that name."

	| initializer |
	writer environment: (SystemDictionary new
		 at: #MCMockAlias put: self mockClassA;
		 yourself).
	initializer := MCMethodDefinition
		               className: #MCMockAlias
		               classIsMeta: true
		               selector: #initialize
		               category: 'class initialization'
		               timeStamp: nil
		               source: 'initialize'.

	writer writeDefinitions: { initializer }.

	self assert: (stream contents includesSubstring: 'MCMockAlias initialize')
]

{ #category : 'tests' }
MCStWriterTest >> testMethodDefinition [

	| line definition |
	definition := (RGMethodDefinition realClass: self mockClassA selector: #one) asMCMethodDefinition.
	"A method loaded from Tonel has no stamp"
	definition timeStamp: '2026-11-28T22:48:19.248897+01:00'.
	writer visitMethodDefinition: definition.
	self assert: (stream contents matchesRegex: self expectedMethodDefinition).

	stream := self newChunkReader.
	line := stream next.
	self assert: line isAllSeparators description: 'Chunk should start with an empty line but I got: ' , line.
	self assertChunkIsWellFormed: stream next.
	self assertMethodChunkIsWellFormed: stream next.
	line := stream next.
	self assert: line isAllSeparators description: 'Chunk should end with an empty line but I got: ' , line
]

{ #category : 'tests' }
MCStWriterTest >> testMethodDefinitionStampFractions [
	"A stamp is a printed DateAndTime: its fraction of a second loses its trailing zeros, and the whole fraction when it is zero."

	#( 0 248000000 248890000 248897000 ) do: [ :nanoSecond |
		| definition |
		definition := (RGMethodDefinition realClass: self mockClassA selector: #one) asMCMethodDefinition.
		definition timeStamp: (DateAndTime
			 year: 2026
			 month: 11
			 day: 28
			 hour: 22
			 minute: 48
			 second: 19
			 nanoSecond: nanoSecond
			 offset: 1 hour) printString.
		stream := String new writeStream.
		(MCStWriter on: stream) visitMethodDefinition: definition.
		self
			assert: (stream contents matchesRegex: self expectedMethodDefinition)
			description: 'Wrong content generated by the MCStWriter. Got: ' , stream contents ]
]

{ #category : 'tests' }
MCStWriterTest >> testMethodDefinitionWithBangs [

	| methodDefinition |
	methodDefinition := (RGMethodDefinition realClass: self class selector: #methodWithBangs) asMCMethodDefinition.
	methodDefinition timeStamp: ''.
	writer visitMethodDefinition: methodDefinition.

	self assertContentsOf: stream contents match: self expectedMethodDefinitionWithBangs.

	stream := self newChunkReader.

	self assert: stream next isAllSeparators.
	self assertChunkIsWellFormed: stream next.
	self assertMethodChunkIsWellFormed: stream next.
	self assert: stream next isAllSeparators
]

{ #category : 'tests' }
MCStWriterTest >> testNotLoadedClassMethod [
	"Check that the chunk header is correct for a class method of a class that isn't part of the running system"
	| definition methodStream methodWriter |

	definition := MCMethodDefinition
		className: #NotALoadedClass
		classIsMeta: true
		selector: #reset
		category: 'imagine'
		timeStamp: nil
		source: 'reset

    ^self doReset'.
	methodStream := String new writeStream.
	methodWriter := MCStWriter new
		stream: methodStream;
		yourself.

	methodWriter writeMethodPreamble: definition.
	self assert: methodStream contents trimBoth
			equals: '!NotALoadedClass class methodsFor: ''imagine'' stamp: ''nil''!'.

]

{ #category : 'tests' }
MCStWriterTest >> testOrganizationDefinition [

	| definition systemPackage |
	systemPackage := self mockPackage systemPackage.
	definition := MCOrganizationDefinition packageName: systemPackage name tagNames: systemPackage tagNames.
	writer visitOrganizationDefinition: definition.

	self assertContentsOf: stream match: 'self packageOrganizer ensurePackage: #MonticelloMocks withTags: #()!
'.
	self assertAllChunksAreWellFormed
]

{ #category : 'tests' }
MCStWriterTest >> testOrganizationDefinition2 [

	| definition |
	definition := MCOrganizationDefinition packageName: #'Package-With-Dashes' tagNames: #( #Tag #'Tag-With-Dashes' ).
	writer visitOrganizationDefinition: definition.
	self assertContentsOf: stream match: 'self packageOrganizer ensurePackage: #''Package-With-Dashes'' withTags: #(#Tag #''Tag-With-Dashes'')!
'.
	self assertAllChunksAreWellFormed
]
