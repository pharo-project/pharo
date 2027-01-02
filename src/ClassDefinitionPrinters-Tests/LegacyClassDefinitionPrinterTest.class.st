Class {
	#name : 'LegacyClassDefinitionPrinterTest',
	#superclass : 'CommonClassDefinitionPrinterTest',
	#category : 'ClassDefinitionPrinters-Tests',
	#package : 'ClassDefinitionPrinters-Tests'
}

{ #category : 'helpers' }
LegacyClassDefinitionPrinterTest >> forClass: aClass [
	^ (ClassDefinitionPrinter legacy for: aClass) definitionString
]

{ #category : 'tests - classes' }
LegacyClassDefinitionPrinterTest >> testArray [

	self
		assert: (self forClass: Array)
		equals: 'ArrayedCollection variableSubclass: #Array
	instanceVariableNames: ''''
	classVariableNames: ''''
	poolDictionaries: ''''
	category: ''Collections-Sequenceable-Base'''
]

{ #category : 'tests - classes' }
LegacyClassDefinitionPrinterTest >> testArrayedCollectionWithPoolDictionary [

	self assert: (self forClass: MockWithPool)
		equals: 'Object subclass: #MockWithPool
	instanceVariableNames: ''''
	classVariableNames: ''''
	poolDictionaries: ''MockPool''
	category: ''ClassDefinitionPrinters-Tests-Mocks'''
]

{ #category : 'tests - classes' }
LegacyClassDefinitionPrinterTest >> testByteString [

	self
		assert: (self forClass: ByteString)
		equals: 'String variableByteSubclass: #ByteString
	instanceVariableNames: ''''
	classVariableNames: ''NonAsciiMap''
	poolDictionaries: ''''
	category: ''Collections-Strings-Base'''
]

{ #category : 'tests - classes' }
LegacyClassDefinitionPrinterTest >> testClassPool [

	self
		assert: (self forClass: MockPool)
		equals: 'SharedPool subclass: #MockPool
	instanceVariableNames: ''''
	classVariableNames: ''AnAuthor Gloups''
	poolDictionaries: ''''
	category: ''ClassDefinitionPrinters-Tests-Mocks'''
]

{ #category : 'tests - metaclasses' }
LegacyClassDefinitionPrinterTest >> testClassSideDoesNotShowPackage [

	self assert: (self forClass: MockWithPool class) equals: 'MockWithPool class
	instanceVariableNames: '''''
]

{ #category : 'tests - metaclasses' }
LegacyClassDefinitionPrinterTest >> testMetaclass [

	self
		assert: (self forClass: Metaclass)
		equals: 'ClassDescription subclass: #Metaclass
	instanceVariableNames: ''thisClass''
	classVariableNames: ''''
	poolDictionaries: ''''
	category: ''Kernel-CodeModel-Classes'''
]

{ #category : 'tests - metaclasses' }
LegacyClassDefinitionPrinterTest >> testMetaclassClass [

	self
		assert: (self forClass: Metaclass class)
		equals: 'Metaclass class
	instanceVariableNames: '''''
]

{ #category : 'tests - classes' }
LegacyClassDefinitionPrinterTest >> testPoint [

	self
		assert: (self forClass: Point)
		equals: 'Object subclass: #Point
	instanceVariableNames: ''x y''
	classVariableNames: ''''
	poolDictionaries: ''''
	category: ''Kernel-BasicObjects'''
]

{ #category : 'tests - classes' }
LegacyClassDefinitionPrinterTest >> testProtoObject [

	self
		assert: (self forClass: ProtoObject)
		equals: 'ProtoObject subclass: #ProtoObject
	instanceVariableNames: ''''
	classVariableNames: ''''
	poolDictionaries: ''''
	category: ''Kernel-Objects''.
ProtoObject superclass: nil'
]

{ #category : 'tests - metaclasses' }
LegacyClassDefinitionPrinterTest >> testSystemAnnouncerClass [

	self
		assert: (self forClass: SystemAnnouncer class)
		equals: 'SystemAnnouncer class
	instanceVariableNames: ''announcer'''
]
