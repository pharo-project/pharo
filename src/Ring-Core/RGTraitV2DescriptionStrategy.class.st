Class {
	#name : 'RGTraitV2DescriptionStrategy',
	#superclass : 'RGBehaviorStrategy',
	#instVars : [
		'layout'
	],
	#category : 'Ring-Core-Kernel',
	#package : 'Ring-Core',
	#tag : 'Kernel'
}

{ #category : 'utilities' }
RGTraitV2DescriptionStrategy >> allSlots [

	| superclassSlots aSuperclass |
	aSuperclass := self owner superclass.
	superclassSlots := OrderedCollection new.
	((aSuperclass == self owner) or: [aSuperclass isNil ]) ifFalse: [
		 superclassSlots addAll: aSuperclass allSlots ].
	^ (superclassSlots, self layout allSlots) asArray
]

{ #category : 'private - backend access' }
RGTraitV2DescriptionStrategy >> classVariablesString [
	"Answer a string of my class variable names separated by spaces."

	^ String streamContents: [ :stream |
		self owner classVarNames
			do: [ :each | stream nextPutAll: each ]
			separatedBy: [ stream space ] ]
]

{ #category : 'copying' }
RGTraitV2DescriptionStrategy >> copyForBehaviorDefinitionPostCopy [

	super copyForBehaviorDefinitionPostCopy.
	layout := self layout copyForBehaviorDefinition.
	layout parent: self owner
]

{ #category : 'initialization' }
RGTraitV2DescriptionStrategy >> defaultLayout [

	^ self owner defaultFixedLayoutStubIn: self
]

{ #category : 'initialization' }
RGTraitV2DescriptionStrategy >> initialize [

	super initialize.

	layout := self unresolvedValue: self defaultLayout.
	self owner environment backend createUnresolvedClassGroupFor: self owner
]

{ #category : 'initialization' }
RGTraitV2DescriptionStrategy >> initializeUnresolved [

	super initializeUnresolved.

	layout := self unresolvedValue: self defaultLayout
]

{ #category : 'utilities' }
RGTraitV2DescriptionStrategy >> instSize [

	^ self owner allInstVarNames size
]

{ #category : 'utilities' }
RGTraitV2DescriptionStrategy >> instVarNames [
	^ self layout instVarNames
]

{ #category : 'private - backend access' }
RGTraitV2DescriptionStrategy >> instanceVariables: aCollectionOfSymbols [

	"specify instance variable names"

	(self owner hasUnresolved: #layout)
		ifTrue: [ self layout: (RGFixedLayout parent: self)].

	(self layout isPointerLayout not and: [ aCollectionOfSymbols isEmpty ])
		ifTrue: [ ^ self ].

	self layout cleanSlots.

	aCollectionOfSymbols do: [ :instVarName |
		layout addSlot: (RGInstanceVariableSlot named: instVarName asSymbol parent: self)]
]

{ #category : 'private - backend access' }
RGTraitV2DescriptionStrategy >> instanceVariablesString [
	"Answer a string of my instance variable names separated by spaces."

	^String streamContents: [ :stream |
		self instVarNames
			do: [ :each | stream nextPutAll: each ]
			separatedBy: [ stream space ] ]
]

{ #category : 'private - backend interface' }
RGTraitV2DescriptionStrategy >> isTrait [

	^true
]

{ #category : 'private - backend access' }
RGTraitV2DescriptionStrategy >> makeResolved [

	super makeResolved.

	layout := self layout makeResolved markAsRingResolved
]

{ #category : 'private - backend interface' }
RGTraitV2DescriptionStrategy >> pvtLayout [

	^ layout value
]

{ #category : 'private - backend interface' }
RGTraitV2DescriptionStrategy >> pvtLayout: anRGLayout [

	self owner environment verifyOwnership: anRGLayout.

	^ layout := anRGLayout
]

{ #category : 'utilities' }
RGTraitV2DescriptionStrategy >> pvtResolvableProperties [

	^ super pvtResolvableProperties, {
		#layout -> layout.
     	}
]

{ #category : 'storing' }
RGTraitV2DescriptionStrategy >> storeOn: aStream [
	aStream
		nextPutAll: '(';
		nextPutAll: self storeName;
		nextPutAll: ' named: '.
	self owner  name storeOn: aStream.
	aStream nextPut: $)
]

{ #category : 'variables' }
RGTraitV2DescriptionStrategy >> trait [

	^ self owner
]

{ #category : 'private - backend access' }
RGTraitV2DescriptionStrategy >> traitTransformationString [

	^ self owner name
]
