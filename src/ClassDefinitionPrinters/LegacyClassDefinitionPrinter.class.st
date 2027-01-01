"
This is a printer that generates the ST80 class defintion syntax (that is, including pool defintion and category:).

The reason we still need this is that there are still parts of the system that use this in Monticello and the Refactoring engine.

When the last users have been fixed, we can remove this class
"
Class {
	#name : 'LegacyClassDefinitionPrinter',
	#superclass : 'ClassDefinitionPrinter',
	#category : 'ClassDefinitionPrinters',
	#package : 'ClassDefinitionPrinters'
}

{ #category : 'internal' }
LegacyClassDefinitionPrinter >> applyCustomizersOn: stream [

	self class customizers do: [ :customizer | customizer legacyClassDefinitionFor: forClass on: stream ]
]

{ #category : 'public api' }
LegacyClassDefinitionPrinter >> classDefinitionString [

	"Answer a String that defines the receiver in the old format using poolDictionaries and category.
	e.g,
	'Object subclass: #Point
		instanceVariableNames: ''x y''
		classVariableNames: ''''
		poolDictionaries: ''''
		category: ''Kernel-BasicObjects'''
	"

	| aStream |
	aStream := (String new: 800) writeStream.
	forClass superclass
		ifNil: [aStream nextPutAll: 'ProtoObject']
		ifNotNil: [aStream nextPutAll: forClass superclassNameForDefinition].
	aStream nextPutAll: forClass kindOfSubclass;
			store: forClass name.
	self applyCustomizersOn: aStream.
	aStream newLine; tab; nextPutAll: 'instanceVariableNames: ';
			store: forClass instanceVariablesString.
	aStream newLine; tab; nextPutAll: 'classVariableNames: ';
			store: forClass classVariablesString.
	aStream newLine; tab; nextPutAll: 'poolDictionaries: ';
			store: forClass sharedPoolsString.
	aStream newLine; tab; nextPutAll: 'category: ';
			store: forClass category asString.

	forClass superclass ifNil: [
		aStream nextPutAll: '.'; newLine.
		aStream nextPutAll: forClass name.
		aStream space; nextPutAll: 'superclass: nil'. ].

	^ aStream contents
]

{ #category : 'public api' }
LegacyClassDefinitionPrinter >> metaclassDefinitionString [

	^ String streamContents: [:stream |
		stream print: forClass.
		stream
			newLine;
			tab;
			nextPutAll: 'instanceVariableNames: ';
			store: forClass instanceVariablesString ]
]
