"
SUnit tests for weak key dictionaries
"
Class {
	#name : 'WeakKeyDictionaryTest',
	#superclass : 'DictionaryTest',
	#instVars : [
		'keys',
		'dict'
	],
	#category : 'Collections-Weak-Tests-Dictionaries',
	#package : 'Collections-Weak-Tests',
	#tag : 'Dictionaries'
}

{ #category : 'testing' }
WeakKeyDictionaryTest class >> shouldInheritSelectors [

^true
]

{ #category : 'coverage' }
WeakKeyDictionaryTest >> classToBeTested [

	^ WeakKeyDictionary
]

{ #category : 'running' }
WeakKeyDictionaryTest >> setUp [
	super setUp.
	keys := (1 to: 1000) collect:[:n| 'key', n asString].
	dict := WeakKeyDictionary new.
	keys do:[:n| dict at: n put: n,n].
	super setUp
]

{ #category : 'accessing' }
WeakKeyDictionaryTest >> size [
	"Answer the number of keys that should be used in testing."
	^1000
]

{ #category : 'tests' }
WeakKeyDictionaryTest >> testClearing [
	keys := nil.
	dict at: self put: nil.
	self assert: dict size equals: self size + 1.

	Smalltalk garbageCollect.

	"Keys are gone but not yet finalized."
	self assert: dict size equals: self size + 1.
	self assert: dict keys size equals: 1.

	"Now the size should be adjusted."
	self assert: dict size equals: 1
]

{ #category : 'tests' }
WeakKeyDictionaryTest >> testAtUpdateInitialAcrossUnrelatedWeakDictionariesDoesNotDeadlock [
	| dictA dictB enteredA enteredB doneA doneB procA procB |
	dictA := self classToBeTested new.
	dictB := self classToBeTested new.
	enteredA := Semaphore new.
	enteredB := Semaphore new.
	doneA := Semaphore new.
	doneB := Semaphore new.
	[
		procA := [
			dictA
				at: #sharedKey
				update: [ :v | v + 1 ]
				initial: [
					enteredA signal.
					enteredB wait.
					10 ].
			doneA signal ] fork.
		procB := [
			dictB
				at: #sharedKey
				update: [ :v | v + 1 ]
				initial: [
					enteredB signal.
					enteredA wait.
					20 ].
			doneB signal ] fork.

		self deny: (doneA waitTimeoutSeconds: 2).
		self deny: (doneB waitTimeoutSeconds: 2).
		self assert: (dictA at: #sharedKey) equals: 10.
		self assert: (dictB at: #sharedKey) equals: 20 ]
		ensure: [
			procA ifNotNil: [ procA terminate ].
			procB ifNotNil: [ procB terminate ] ]
]

{ #category : 'tests' }
WeakKeyDictionaryTest >> testConcurrentMutationDuringMourning [
	| keyClass weakDict deadKey triggerKey liveKey deadAssoc fired |
	keyClass := Object newAnonymousSubclass.
	keyClass addInstVarNamed: 'onCompare'.
	keyClass compile: 'hash ^ 1'.
	keyClass compile: '= other
		onCompare ifNotNil: [ :hook |
			onCompare := nil.
			hook value ].
		^ self == other'.

	weakDict := WeakKeyDictionary new: 8.
	deadKey := keyClass new.
	triggerKey := keyClass new.
	liveKey := keyClass new.
	weakDict at: deadKey put: #dead.
	weakDict at: triggerKey put: #trigger.
	weakDict at: liveKey put: #alive.
	deadAssoc := weakDict associationAt: deadKey.
	fired := false.
	triggerKey instVarNamed: #onCompare put: [
		fired := true.
		[ deadAssoc mourn ] forkAt: Processor activePriority + 1.
		Processor yield ].

	self assert: (weakDict at: liveKey) equals: #alive.
	self assert: fired.
	self deny: (weakDict includesKey: deadKey)
]

{ #category : 'tests' }
WeakKeyDictionaryTest >> testGrow [
	keys := nil.
	dict at: self put: nil.
	Smalltalk garbageCollect.

	"Keys are gone but not yet finalized."
	dict grow
]

{ #category : 'tests' }
WeakKeyDictionaryTest >> testMournDoesNotRemoveReplacedEqualKey [
	| weakDict firstKey secondKey oldAssoc |
	weakDict := WeakKeyDictionary new.
	firstKey := String with: $a with: $b.
	secondKey := String with: $a with: $b.
	self assert: firstKey equals: secondKey.
	self deny: firstKey identicalTo: secondKey.

	weakDict at: firstKey put: 10.
	oldAssoc := weakDict associationAt: firstKey.
	weakDict removeKey: firstKey.
	weakDict at: secondKey put: 20.

	oldAssoc mourn.

	self assert: (weakDict includesKey: secondKey).
	self assert: (weakDict at: secondKey) equals: 20
]
