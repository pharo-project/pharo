Class {
	#name : 'TFPoolTest',
	#superclass : 'TestCase',
	#category : 'UnifiedFFI-Tests-Tests',
	#package : 'UnifiedFFI-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
TFPoolTest >> testGrowBy [
	| pool |

	pool := TFPool newProvider: [ 1 ] size: 5 releaseBlock: [:x | ].

	5 timesRepeat: [ pool takeOne ].
	self assert: pool size equals: 5.
	pool takeOne.
	self assert: pool size equals: 7
]

{ #category : 'tests' }
TFPoolTest >> testGrowFromInitialSizeZeroAndOne [
	| nextId poolZero poolOne |
	nextId := 0.
	poolZero := TFPool newProvider: [ nextId := nextId + 1 ] size: 0 releaseBlock: nil.
	self assert: poolZero takeOne equals: 1.
	self assert: poolZero takeOne equals: 2.

	poolOne := TFPool newProvider: [ nextId := nextId + 1 ] size: 1 releaseBlock: nil.
	self assert: poolOne takeOne equals: 3.
	self assert: poolOne takeOne equals: 4.
	poolOne returnOne: 4.
	poolOne returnOne: 3.
	"Returning when already full with nil releaseBlock must not raise MNU"
	poolOne returnOne: 99
]

{ #category : 'tests' }
TFPoolTest >> testPopulate [
	| pool |

	pool := TFPool newProvider: [ 1 ] size: 5 releaseBlock: [:x | ].

	self assert: pool elements equals: #(1 1 1 1 1).
	pool growBy: 5.
	self assert: pool elements equals: #(1 1 1 1 1 1 1 1 1 1)
]

{ #category : 'tests' }
TFPoolTest >> testReleaseSkipsCheckedOutSlotsAndHandlesLateReturns [
	| nextId released pool checkedOut |
	nextId := 0.
	released := OrderedCollection new.
	pool := TFPool
		newProvider: [ nextId := nextId + 1 ]
		size: 3
		releaseBlock: [ :item |
			self assert: item isNotNil.
			released add: item ].

	checkedOut := pool takeOne.
	self assert: checkedOut equals: 1.

	pool release.
	self assert: released asArray equals: #(2 3).
	self assert: pool size equals: 0.

	"Idempotent second release and late return of checked-out item"
	pool release.
	pool returnOne: checkedOut.
	self assert: released asArray equals: #(2 3 1)
]

{ #category : 'tests' }
TFPoolTest >> testReturnOne [
	| pool |

	pool := TFPool newProvider: [ 1 ] size: 2 releaseBlock: [:x | ].

	pool takeOne; takeOne.
	self assert: pool isEmpty.
	self assert: pool size equals: 2.
	pool returnOne: 42.
	self deny: pool isEmpty.
	self assert: pool takeOne equals: 42.
	self assert: pool size equals: 2
]

{ #category : 'tests' }
TFPoolTest >> testReturnOneIgnoresNilAndNegativeInitialSizeClampsToZero [
	| nextId released pool first |
	nextId := 0.
	released := OrderedCollection new.
	pool := TFPool
		newProvider: [ nextId := nextId + 1 ]
		size: -2
		releaseBlock: [ :item | released add: item ].
	self assert: pool size equals: 0.
	first := pool takeOne.
	self assert: first equals: 1.
	pool returnOne: nil.
	self assert: pool isEmpty.
	self assert: pool takeOne equals: 2.
	pool returnOne: first.
	pool returnOne: nil.
	self assertEmpty: released
]

{ #category : 'tests' }
TFPoolTest >> testTakeOne [
	| pool i |

	i := 0.
	pool := TFPool newProvider: [ i := i + 1 ] size: 2 releaseBlock: [:x | ].

	self assert: pool takeOne equals: 1.
	self assert: pool takeOne equals: 2.
	self assert: pool takeOne equals: 3
]
