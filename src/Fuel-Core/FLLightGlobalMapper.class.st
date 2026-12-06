"
I map classes, traits, and global objects that belong to Smalltalk dictionary. I collaborate in serialization default behavior. 

For example, the global Transcript as well as any class in the image, are mapped by me.
"
Class {
	#name : 'FLLightGlobalMapper',
	#superclass : 'FLMapper',
	#instVars : [
		'globals'
	],
	#category : 'Fuel-Core-Mappers',
	#package : 'Fuel-Core',
	#tag : 'Mappers'
}

{ #category : 'instances' }
FLLightGlobalMapper class >> instanceFollowedByGeneralMapper [
	"A global mapper followed by a general mapper, as a serialization chains them. Mappers read the analysis of the current Fuel context when they are created, so they are built inside one."

	<sampleInstance>
	| serializer mapper |
	serializer := FLSerializer new
		              onStream: ByteArray new writeStream;
		              yourself.
	mapper := nil.
	serializer useDuring: [
		FLAnalysis new.
		mapper := self new
			          next: FLLightGeneralMapper new;
			          yourself ].
	^ mapper
]

{ #category : 'initialization' }
FLLightGlobalMapper >> initialize [
	super initialize.
	
	globals := self configuration globals values asIdentitySet
]

{ #category : 'mapping' }
FLLightGlobalMapper >> mapAndTrace: anObject [
	"Uses the Chain of Responsibility pattern to answer the cluster which maps with the received object."

	(globals includes: anObject) 
		ifTrue: [ self mapAndTraceByClusterName: anObject to: FLGlobalValueCluster ]
		ifFalse: [ next mapAndTrace: anObject ]
]
