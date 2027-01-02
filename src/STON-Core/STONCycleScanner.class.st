"
I perform a linear-time Tarjan strongly-connected-components scan over the STON serialization graph by dispatching through #stonOn: without writing output bytes, recording every Association instance that participates in any directed reference cycle regardless of DFS entry order.

Note: Objects reachable from an Association have their #stonOn: method invoked once during this pre-scan before actual output serialization, so custom #stonOn: implementations should not destructively consume one-shot state.
"
Class {
	#name : 'STONCycleScanner',
	#superclass : 'STONWriter',
	#instVars : [
		'indices',
		'lowlinks',
		'stack',
		'onStack',
		'nextIndex',
		'currentNode',
		'cyclicAssociations'
	],
	#classVars : [
		'ScannerMutex',
		'ScannersByWriter'
	],
	#category : 'STON-Core-Writer',
	#package : 'STON-Core',
	#tag : 'Writer'
}

{ #category : 'instance creation' }
STONCycleScanner class >> forWriter: aWriter [

	^ (ScannerMutex ifNil: [ ScannerMutex := Mutex new ]) critical: [
		  (ScannersByWriter ifNil: [
			   ScannersByWriter := WeakIdentityKeyDictionary new ])
			  at: aWriter
			  ifAbsentPut: [ self new ] ]
]

{ #category : 'cleanup' }
STONCycleScanner class >> resetForWriter: aWriter [

	ScannersByWriter ifNil: [ ^ self ].
	(ScannerMutex ifNil: [ ScannerMutex := Mutex new ]) critical: [
		ScannersByWriter
			at: aWriter
			ifPresent: [ :scanner | scanner reset ] ]
]

{ #category : 'private' }
STONCycleScanner >> encodeCharacter: char [
]

{ #category : 'private' }
STONCycleScanner >> encodeKey: key value: value [

	self nextPut: key.
	self nextPut: value
]

{ #category : 'writing' }
STONCycleScanner >> encodeList: elements [

	elements do: [ :each | self nextPut: each ]
]

{ #category : 'writing' }
STONCycleScanner >> encodeMap: pairs [

	pairs keysAndValuesDo: [ :key :value |
		self nextPut: key.
		self nextPut: value ]
]

{ #category : 'private' }
STONCycleScanner >> encodeString: string [
]

{ #category : 'private' }
STONCycleScanner >> indentedDo: block [

	block value
]

{ #category : 'initialization' }
STONCycleScanner >> initialize [

	super initialize.
	writeStream := NullStream new.
	indices := IdentityDictionary new.
	lowlinks := IdentityDictionary new.
	stack := OrderedCollection new.
	onStack := IdentitySet new.
	nextIndex := 0.
	cyclicAssociations := IdentitySet new
]

{ #category : 'private' }
STONCycleScanner >> listElementSeparator [
]

{ #category : 'private' }
STONCycleScanner >> mapElementSeparator [
]

{ #category : 'private' }
STONCycleScanner >> newlineIndent [
]

{ #category : 'public' }
STONCycleScanner >> nextPut: anObject [

	| existingIndex |
	anObject stonContainSubObjects ifFalse: [ ^ self ].
	existingIndex := indices at: anObject ifAbsent: [ nil ].
	existingIndex ifNotNil: [
		^ self recordEdgeToVisited: anObject index: existingIndex ].
	self visitNewNode: anObject
]

{ #category : 'private' }
STONCycleScanner >> popStronglyConnectedComponentRootedAt: rootNode [

	| top |
	stack last == rootNode ifTrue: [
		stack removeLast.
		onStack remove: rootNode.
		^ self ].
	[
		top := stack removeLast.
		onStack remove: top.
		top class == STON associationClass
			ifTrue: [ cyclicAssociations add: top ].
		top == rootNode ] whileFalse
]

{ #category : 'private' }
STONCycleScanner >> prettyPrintSpace [
]

{ #category : 'private' }
STONCycleScanner >> recordEdgeToVisited: anObject index: existingIndex [

	(onStack includes: anObject) ifFalse: [ ^ self ].
	(anObject == currentNode and: [
		 anObject class == STON associationClass ])
		ifTrue: [ cyclicAssociations add: anObject ].
	currentNode ifNotNil: [
		| currentLow |
		currentLow := lowlinks at: currentNode.
		existingIndex < currentLow
			ifTrue: [ lowlinks at: currentNode put: existingIndex ] ]
]

{ #category : 'initialization' }
STONCycleScanner >> reset [

	super reset.
	indices removeAll.
	lowlinks removeAll.
	stack removeAll.
	onStack removeAll.
	nextIndex := 0.
	currentNode := nil.
	cyclicAssociations removeAll
]

{ #category : 'testing' }
STONCycleScanner >> scanAndCheckAssociation: association [

	self nextPut: association.
	^ cyclicAssociations includes: association
]

{ #category : 'private' }
STONCycleScanner >> shortListElementSeparator [
]

{ #category : 'private' }
STONCycleScanner >> visitNewNode: anObject [

	| nodeIndex parentNode childLow |
	nextIndex := nextIndex + 1.
	nodeIndex := nextIndex.
	indices at: anObject put: nodeIndex.
	lowlinks at: anObject put: nodeIndex.
	stack addLast: anObject.
	onStack add: anObject.
	parentNode := currentNode.
	currentNode := anObject.
	anObject stonOn: self.
	currentNode := parentNode.
	childLow := lowlinks at: anObject.
	parentNode ifNotNil: [
		| parentLow |
		parentLow := lowlinks at: parentNode.
		childLow < parentLow
			ifTrue: [ lowlinks at: parentNode put: childLow ] ].
	childLow = nodeIndex
		ifTrue: [ self popStronglyConnectedComponentRootedAt: anObject ]
]

{ #category : 'private' }
STONCycleScanner >> with: object do: block [

	block value
]

{ #category : 'writing' }
STONCycleScanner >> writeAssociation: association [

	self nextPut: association key.
	self nextPut: association value
]

{ #category : 'writing' }
STONCycleScanner >> writeBoolean: boolean [
]

{ #category : 'writing' }
STONCycleScanner >> writeFloat: float [
]

{ #category : 'writing' }
STONCycleScanner >> writeFraction: fraction [
]

{ #category : 'writing' }
STONCycleScanner >> writeInteger: integer [
]

{ #category : 'writing' }
STONCycleScanner >> writeList: collection [

	collection do: [ :each | self nextPut: each ]
]

{ #category : 'writing' }
STONCycleScanner >> writeMap: hashedCollection [

	hashedCollection keysAndValuesDo: [ :key :value |
		self nextPut: key.
		self nextPut: value ]
]

{ #category : 'writing' }
STONCycleScanner >> writeNull [
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: anObject [

	| objectClass |
	objectClass := anObject class.
	objectClass stonAllInstVarNames do: [ :each |
		objectClass
			slotNamed: each
			ifFound: [ :slot |
				(slot read: anObject) ifNotNil: [ :value |
					self nextPut: value ] ] ]
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: anObject do: block [

	block value
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: object listSingleton: element [

	self nextPut: element
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: anObject named: stonName do: block [

	block value
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: object named: stonName listSingleton: element [

	self nextPut: element
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: object streamList: block [

	block value: (STONListWriter on: self)
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: object streamMap: block [

	block value: (STONMapWriter on: self)
]

{ #category : 'writing' }
STONCycleScanner >> writeObject: object streamShortList: block [

	block value: (STONShortListWriter on: self)
]

{ #category : 'writing' }
STONCycleScanner >> writeReference: index [
]

{ #category : 'writing' }
STONCycleScanner >> writeScaledDecimal: scaledDecimal [
]

{ #category : 'writing' }
STONCycleScanner >> writeString: string [
]

{ #category : 'writing' }
STONCycleScanner >> writeSymbol: symbol [
]
