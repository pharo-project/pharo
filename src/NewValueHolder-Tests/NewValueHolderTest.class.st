"
Unit tests for new ValueHolder
"
Class {
	#name : 'NewValueHolderTest',
	#superclass : 'TestCase',
	#category : 'NewValueHolder-Tests',
	#package : 'NewValueHolder-Tests'
}

{ #category : 'tests' }
NewValueHolderTest >> testChange [
	| valueHolder fired |
	valueHolder := CollectionValueHolder value: 'word'.
	self assert: valueHolder value equals: 'word'.
	fired := false.
	valueHolder whenChangedDo: [ fired := true ].
	valueHolder value: 'new'.
	self assert: fired.
	self assert: valueHolder value equals: 'new'
]

{ #category : 'tests' }
NewValueHolderTest >> testEqualityAndHash [

	| first second different set cyclic |
	first := ValueHolder new contents: 'alpha'; yourself.
	second := ValueHolder new contents: 'alpha'; yourself.
	different := ValueHolder new contents: 'beta'; yourself.
	self assert: first equals: second.
	self assert: first hash equals: second hash.
	self deny: first equals: different.
	set := Set with: first.
	self assert: (set includes: second).
	first contents: 'mutated'.
	self assert: (set includes: first).

	cyclic := ValueHolder new.
	cyclic contents: cyclic.
	self assert: cyclic equals: cyclic.
	self assert: cyclic hash equals: first hash
]

{ #category : 'tests' }
NewValueHolderTest >> testValuesInBlock [
	| valueHolder old new ann |
	valueHolder := CollectionValueHolder value: 'old'.
	valueHolder
		whenChangedDo: [ :newValue :oldValue :a |
			new := newValue.
			old := oldValue.
			ann := a ].
	valueHolder value: 'new'.
	self assert: old equals: 'old'.
	self assert: new equals: 'new'.
	self assert: (ann isMemberOf: ValueChanged)
]
