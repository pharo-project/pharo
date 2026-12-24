"
A trait for test purposes
"
Trait {
	#name : 'TSequencedConcatenationTest',
	#category : 'Collections-Abstract-Tests-Traits',
	#package : 'Collections-Abstract-Tests',
	#tag : 'Traits'
}

{ #category : 'requirements' }
TSequencedConcatenationTest >> empty [
	self explicitRequirement
]

{ #category : 'requirements' }
TSequencedConcatenationTest >> firstCollection [
" return a collection that will be the first part of the concatenation"
	self explicitRequirement
]

{ #category : 'requirements' }
TSequencedConcatenationTest >> secondCollection [
" return a collection that will be the second part of the concatenation"
	self explicitRequirement
]

{ #category : 'tests - fixture' }
TSequencedConcatenationTest >> test0FixtureSequencedConcatenationTest [
	self empty.
	self assertEmpty: self empty.
	self firstCollection.
	self secondCollection
]

{ #category : 'tests - concatenation' }
TSequencedConcatenationTest >> testConcatenationAnswersANewCollection [

	| first second result |
	first := self firstCollection.
	second := self secondCollection.
	result := first , second.
	self deny: result identicalTo: first.
	self deny: result identicalTo: second
]

{ #category : 'tests - concatenation' }
TSequencedConcatenationTest >> testConcatenationContainsBothCollectionsInOrder [

	| first second result |
	first := self firstCollection.
	second := self secondCollection.
	result := first , second.
	self assert: result size equals: first size + second size.
	1 to: first size do: [ :i | self assert: (result at: i) equals: (first at: i) ].
	1 to: second size do: [ :i | self assert: (result at: first size + i) equals: (second at: i) ]
]

{ #category : 'tests - concatenation' }
TSequencedConcatenationTest >> testConcatenationDoesNotModifyTheCollections [

	| first second firstCopy secondCopy |
	first := self firstCollection.
	second := self secondCollection.
	firstCopy := first copy.
	secondCopy := second copy.
	first , second.
	self assert: first equals: firstCopy.
	self assert: second equals: secondCopy
]

{ #category : 'tests - concatenation' }
TSequencedConcatenationTest >> testConcatenationWithEmpty [

	| second result |
	second := self secondCollection.
	result := self empty , second.
	self assert: result size equals: second size.
	1 to: second size do: [ :i | self assert: (result at: i) equals: (second at: i) ]
]

{ #category : 'tests - streaming' }
TSequencedConcatenationTest >> testNewStreamContentsReturnsCollectionOfCorrectSize [
	| result item originalSize |
	originalSize := 10.
	item := self firstCollection first.
	result := self collectionClass
		new: originalSize
		streamContents: [ :stream |
			1 to: originalSize + 1 do: [ :each | stream nextPut: item ].
			stream position: originalSize ].
	self assert: result size equals: originalSize
]

{ #category : 'tests - streaming' }
TSequencedConcatenationTest >> testStreamContents [
	| result |
	result:= self collectionClass streamContents: [ :s|
		s
			nextPutAll: self firstCollection;
			nextPutAll: self secondCollection ].
	self assert: result equals: self firstCollection, self secondCollection
]

{ #category : 'tests - streaming' }
TSequencedConcatenationTest >> testStreamContentsSized [
	| result |
	result:= self collectionClass new: 1 streamContents: [ :s|
		s
			nextPutAll: self firstCollection;
			nextPutAll: self secondCollection ].
	self assert: result equals: self firstCollection, self secondCollection.

	result:= self collectionClass new: 1000 streamContents: [ :s|
		s
			nextPutAll: self firstCollection;
			nextPutAll: self secondCollection ].
	self assert: result equals: self firstCollection, self secondCollection
]
