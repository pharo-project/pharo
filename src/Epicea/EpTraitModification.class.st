"
I represent the modification of a trait.
"
Class {
	#name : 'EpTraitModification',
	#superclass : 'EpTraitChange',
	#instVars : [
		'oldTrait',
		'newTrait'
	],
	#category : 'Epicea-Model',
	#package : 'Epicea',
	#tag : 'Model'
}

{ #category : 'instance creation' }
EpTraitModification class >> oldTrait: anOldTrait newTrait: aNewTrait [

	^ self basicNew
		initializeOldTrait: anOldTrait newTrait: aNewTrait;
		yourself
]

{ #category : 'visitor' }
EpTraitModification >> accept: aVisitor [

	^ aVisitor visitTraitModification: self
]

{ #category : 'accessing' }
EpTraitModification >> behaviorAffected [
	^ newTrait
]

{ #category : 'accessing' }
EpTraitModification >> behaviorAffectedName [

	^ newTrait name
]

{ #category : 'accessing' }
EpTraitModification >> fileOutEntryOn: aWriteStream [
	"Write a code chunk to modify the receiver's trait on aWriteStream"

	| realClass exporter |
	realClass := self newTrait realClass.
	exporter := CodeExporterV100 onStream: aWriteStream.
	exporter writeClassDefinitionOf: realClass.
	exporter writeClassCommentOf: realClass.
	aWriteStream nextPutAll: String newLine
]

{ #category : 'testing' }
EpTraitModification >> hasChanges [
	^ oldTrait definitionSource ~= newTrait definitionSource or: [
		oldTrait classSide definitionSource ~= newTrait classSide definitionSource ]
]

{ #category : 'initialization' }
EpTraitModification >> initializeOldTrait: anOldTrait newTrait: aNewTrait [

	self initialize.
	oldTrait := anOldTrait asEpiceaRingDefinition.
	newTrait := aNewTrait asEpiceaRingDefinition
]

{ #category : 'accessing' }
EpTraitModification >> newTrait [

	^ newTrait
]

{ #category : 'accessing' }
EpTraitModification >> oldTrait [

	^ oldTrait
]
