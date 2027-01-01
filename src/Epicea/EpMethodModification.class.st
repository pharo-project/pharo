"
I represent a modification of a method in a class or a trait.
"
Class {
	#name : 'EpMethodModification',
	#superclass : 'EpMethodChange',
	#instVars : [
		'oldMethod',
		'newMethod'
	],
	#category : 'Epicea-Model',
	#package : 'Epicea',
	#tag : 'Model'
}

{ #category : 'instance creation' }
EpMethodModification class >> oldMethod: anOldMethod newMethod: aNewMethod [

	^ self basicNew
		initializeWithOldMethod: anOldMethod
		newMethod: aNewMethod;
		yourself
]

{ #category : 'visitor' }
EpMethodModification >> accept: aVisitor [

	^ aVisitor visitMethodModification: self
]

{ #category : 'accessing' }
EpMethodModification >> affectedPackageName [

	^ self newMethod package
]

{ #category : 'accessing' }
EpMethodModification >> fileOutEntryOn: aWriteStream [
	"File out the receiver into aWriteStream if its affected method was not already deleted"

	self methodAffected realParent ifNotNil: [ 
		(CodeExporterV100 onStream: aWriteStream)
			writeMethod: self methodAffected originMethod ]
]

{ #category : 'initialization' }
EpMethodModification >> initializeWithOldMethod: anOldMethod newMethod: aNewMethod [

	self initialize.
	oldMethod := anOldMethod asEpiceaRingDefinition.
	newMethod := aNewMethod asEpiceaRingDefinition
]

{ #category : 'testing' }
EpMethodModification >> matches: aString [
	"Answer <true> if the receiver matches in affected name, new source code, or old source code"

	^ (super matches: aString) or: [
		  self oldSourceCode
			  ifNil: [ false ]
			  ifNotNil: [ :source | source asLowercase includesSubstring: aString asLowercase ] ]
]

{ #category : 'accessing' }
EpMethodModification >> methodAffected [

	^ newMethod
]

{ #category : 'accessing' }
EpMethodModification >> newMethod [

	^ newMethod
]

{ #category : 'accessing' }
EpMethodModification >> newProtocol [

	^ newMethod protocol
]

{ #category : 'accessing' }
EpMethodModification >> newSourceCode [

	^ newMethod sourceCode
]

{ #category : 'accessing' }
EpMethodModification >> oldMethod [

	^ oldMethod
]

{ #category : 'accessing' }
EpMethodModification >> oldProtocol [

	^ oldMethod protocol
]

{ #category : 'accessing' }
EpMethodModification >> oldSourceCode [

	^ oldMethod sourceCode
]
