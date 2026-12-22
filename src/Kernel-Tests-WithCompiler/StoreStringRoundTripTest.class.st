"
I test that evaluating the store string of an object gives an equal object.
"
Class {
	#name : 'StoreStringRoundTripTest',
	#superclass : 'TestCase',
	#category : 'Kernel-Tests-WithCompiler',
	#package : 'Kernel-Tests-WithCompiler'
}

{ #category : 'tests' }
StoreStringRoundTripTest >> testAssociationWithNegativeInteger [
	| association storeString evaluated |
	association := 'a'-> -1.

	storeString := String streamContents: [ :s | association storeOn: s ].

	evaluated := Smalltalk compiler evaluate: storeString.

	self assert: association equals: evaluated
]

{ #category : 'tests' }
StoreStringRoundTripTest >> testAssociationWithPositiveInteger [
	| association storeString evaluated |
	association := 'a'-> 1.
	storeString := String streamContents: [ :s | association storeOn: s ].

	evaluated := Smalltalk compiler evaluate: storeString.

	self assert: association equals: evaluated
]

{ #category : 'tests' }
StoreStringRoundTripTest >> testDate [

	| date expected actual |
	date := Date year: 1973 day: 153.
	expected := '(Date readFrom: ''1973-06-02'' pattern: ''yyyy-mm-dd'')'.
	actual := date storeString.
	self
		assert: actual equals: expected;
		assert: (OpalEvaluator new evaluate: expected) equals: date "Evaluating expected to avoid surprises when evaluating"
]

{ #category : 'tests' }
StoreStringRoundTripTest >> testSmallDictionaries [

	{ SmallDictionary. SmallIdentityDictionary } do: [ :each |
		| dictionary storeString evaluated |
		dictionary := each new.
		dictionary
			add: #a -> 1;
			add: #b -> 30;
			add: #c -> 1;
			add: #d -> -2.
		storeString := String streamContents: [ :s | dictionary storeOn: s ].
		evaluated := OpalEvaluator new evaluate: storeString.
		self assert: dictionary equals: evaluated ]
]
