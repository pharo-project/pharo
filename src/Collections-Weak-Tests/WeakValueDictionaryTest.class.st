"
SUnit tests for weak value dictionaries
"
Class {
	#name : 'WeakValueDictionaryTest',
	#superclass : 'DictionaryTest',
	#category : 'Collections-Weak-Tests-Dictionaries',
	#package : 'Collections-Weak-Tests',
	#tag : 'Dictionaries'
}

{ #category : 'testing' }
WeakValueDictionaryTest class >> shouldInheritSelectors [

^true
]

{ #category : 'coverage' }
WeakValueDictionaryTest >> classToBeTested [

	^ WeakValueDictionary
]

{ #category : 'accessing' }
WeakValueDictionaryTest >> dictionaryWithGarbageCollectedValue [

	| dictionary |
	dictionary := self classToBeTested new.
	dictionary at: self keyWithGarbageCollectedValue put: Object new.
	Smalltalk garbageCollect.
	^ dictionary
]

{ #category : 'accessing' }
WeakValueDictionaryTest >> keyWithGarbageCollectedValue [

	^ #a
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAssociationAtIfPresentAndIfAbsentUnwrapAndSkipCollected [
	| dictionary presentCalled assoc |
	dictionary := self dictionaryWithGarbageCollectedValue.
	presentCalled := false.
	self assert: (dictionary associationAt: self keyWithGarbageCollectedValue ifPresent: [ :a | presentCalled := true ]) isNil.
	self deny: presentCalled.
	self assert: (dictionary associationAt: self keyWithGarbageCollectedValue ifAbsent: [ #missing ]) equals: #missing.

	dictionary at: #explicitNil put: nil.
	assoc := dictionary associationAt: #explicitNil ifPresent: [ :a | a ].
	self assert: assoc key equals: #explicitNil.
	self assert: assoc value isNil
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAssociationsWithGarbageCollectedValue [
	self assertEmpty: self dictionaryWithGarbageCollectedValue associations
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAtGarbageCollectedValueRaisesNotFound [

	self
		should: [ self dictionaryWithGarbageCollectedValue at: self keyWithGarbageCollectedValue ]
		raise: NotFound
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAtIfAbsentPutWithGarbageCollectedValue [

	| dictionary |
	dictionary := self dictionaryWithGarbageCollectedValue.

	self
		assert:
			(dictionary
				at: self keyWithGarbageCollectedValue
				ifAbsentPut: [ 42 ])
		equals: 42.

	self assert: (dictionary includes: 42)
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAtIfAbsentWithGarbageCollectedValue [

	self
		assert:
			(self dictionaryWithGarbageCollectedValue
				at: self keyWithGarbageCollectedValue
				ifAbsent: [ 42 ])
		equals: 42
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAtIfPresent [
	"Non regression test. Before we were sending #value on the value while giving it to the block to evaluate."

	| d block |
	d := self classToBeTested new.
	d at: 1 put: (block := [ 2 ]).

	d at: 1 ifPresent: [ :v | self assert: v identicalTo: block ]
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAtIfPresentIfAbsentWithGarbageCollectedValue [

	self
		assert:
			(self dictionaryWithGarbageCollectedValue
				at: self keyWithGarbageCollectedValue
				ifPresent: [ 41 ]
				ifAbsent: [ 42 ])
		equals: 42
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testAtIfPresentWithGarbageCollectedValue [

	| dictionary |
	dictionary := self dictionaryWithGarbageCollectedValue.

	self
		assert:
			(dictionary
				at: self keyWithGarbageCollectedValue
				ifPresent: [ 42 ])
		equals: nil
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testDoesNotIncludeNilAfterGarbageCollection [

	self deny: (self dictionaryWithGarbageCollectedValue includes: nil)
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testGrowAndRehashPurgeTombstonesAndSyncTally [
	| dictionary initialCapacity |
	dictionary := self classToBeTested new.
	1 to: 20 do: [ :i | dictionary at: i put: Object new ].
	dictionary at: #survivor put: #alive.
	SmalltalkImage current garbageCollect.

	dictionary rehash.
	self assert: dictionary size equals: 1.
	self assert: (dictionary instVarNamed: #tally) equals: 1.
	self assert: (dictionary at: #survivor) equals: #alive.

	dictionary := self classToBeTested new.
	initialCapacity := dictionary capacity.
	1 to: 40 do: [ :i |
		dictionary at: i put: Object new.
		SmalltalkImage current garbageCollect ].
	self assert: dictionary capacity <= (initialCapacity * 4)
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testIncludesKeyAnswerFalseForGarbageCollectedValues [
	"This test should not be called #testIncludesKey to not override that test of the same name in the superclass."

	self deny: (self dictionaryWithGarbageCollectedValue includesKey: self keyWithGarbageCollectedValue)
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testKeysAndValuesDoWithGarbageCollectedValue [

	self dictionaryWithGarbageCollectedValue keysAndValuesDo: [:key :value | self fail ]
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testRehashDoesNotTransformAssociations [
	| d |
	d := self classToBeTested new.
	d at: 1 put: 2.
	self assert: (d privateAssociations anyOne isKindOf: WeakValueAssociation).
	d rehash.
	self assert: (d privateAssociations anyOne isKindOf: WeakValueAssociation)
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testRemoveKeyAndFilteredCollectUnwrapCollectionElement [
	| dictionary rejected selected |
	dictionary := self dictionaryWithGarbageCollectedValue.
	self
		assert: (dictionary removeKey: self keyWithGarbageCollectedValue ifAbsent: [ #gone ])
		equals: #gone.

	dictionary at: #nilKey put: nil.
	self assert: (dictionary removeKey: #nilKey) isNil.
	self deny: (dictionary includesKey: #nilKey).

	dictionary at: #nilKey put: nil.
	dictionary at: #numKey put: 5.
	rejected := dictionary
		reject: [ :v | v = 5 ]
		thenCollect: [ :v |
			self assert: v isNil.
			#mappedNil ].
	self assert: (rejected at: #nilKey) equals: #mappedNil.
	self deny: (rejected includesKey: #numKey).

	selected := dictionary
		select: [ :v | v isNil ]
		thenCollect: [ :v | #keptNil ].
	self assert: (selected at: #nilKey) equals: #keptNil.
	self deny: (selected includesKey: #numKey)
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testReturnedAssociationsAreRight [
	| dictionary |
	dictionary := self classToBeTested new.
	dictionary at: 'test' put: nil.
	dictionary at: 'test2' put: 1.
	self assert: (dictionary associationAt: 'test') value isNil.
	self assert: (dictionary associationAt: 'test2') value equals: 1
]

{ #category : 'tests - size capacity' }
WeakValueDictionaryTest >> testSize [
	| d |
	d := self classToBeTested new.
	self assert: d size equals: 0.
	d at: 1 put: 2.
	d at: 2 put: nil.
	self assert: d size equals: 2
]

{ #category : 'tests' }
WeakValueDictionaryTest >> testSizeWithGarbageCollectedValue [

	self
		assert: self dictionaryWithGarbageCollectedValue size
		equals: 0
]
