Class {
	#name : 'MCExtensionDefinition',
	#superclass : 'MCClassDefinition',
	#instVars : [
		'extendedClassName'
	],
	#category : 'Monticello-Model',
	#package : 'Monticello-Model'
}

{ #category : 'visiting' }
MCExtensionDefinition >> accept: aVisitor [

	^ aVisitor visitExtensionDefinition: self
]

{ #category : 'accessing' }
MCExtensionDefinition >> extendedClassName [

	^ extendedClassName
]

{ #category : 'accessing' }
MCExtensionDefinition >> extendedClassName: aString [

	extendedClassName := aString
]

{ #category : 'testing' }
MCExtensionDefinition >> isExtensionDefinition [

	^ true
]

{ #category : 'installing' }
MCExtensionDefinition >> loadWithLoader: aLoader [

	| targetEnvironment extendedClass |
	targetEnvironment := aLoader targetEnvironment ifNil: [ self class environment ].
	extendedClass := targetEnvironment at: extendedClassName asSymbol.
	[
	self class classInstaller make: [ :builder |
		builder
			name: name;
			extendedClass: extendedClass;
			tag: self tagName;
			package: self packageName;
			comment: comment stamp: self commentStamp;
			beExtension;
			environment: targetEnvironment ] ]
		on: Warning , DuplicatedVariableError
		do: [ :ex |
			aLoader isStrict
				ifTrue: [ ex pass ]
				ifFalse: [ ex resume ] ]
]

{ #category : 'printing' }
MCExtensionDefinition >> printDefinitionOn: stream [

	stream
		nextPutAll: 'Extension << #' , self className;
		newLine;
		tab;
		nextPutAll: 'extendedClass: #';
		nextPutAll: extendedClassName;
		newLine.

	stream
		tab;
		nextPutAll: 'package: ';
		store: self category asString
]

{ #category : 'comparing' }
MCExtensionDefinition >> requirements [

	^ { extendedClassName asSymbol }
]
