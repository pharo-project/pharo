"
A ReCollectionProtocolRuleTest is a test class for testing the behavior of ReCollectionProtocolRule
"
Class {
	#name : 'ReCollectionProtocolRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Coding Idiom Violation',
	#package : 'General-Rules-Tests',
	#tag : 'Coding Idiom Violation'
}

{ #category : 'helpers' }
ReCollectionProtocolRuleTest >> assertRewriteOf: aLoop is: anExpectedCode on: aCollection [
	"Check that the rule proposes the expected code for the loop, and that this code fills `result` with the same elements in the same order."

	| before critiques |
	self generateMethod: (self methodWith: aLoop).
	before := self perform: #methodOn: with: aCollection.
	critiques := (ReCriticEngine nodeCritiquesOf: self class >> #methodOn:) select: [ :each | each rule class = self subjectUnderTest ].
	self assert: critiques size equals: 1.
	critiques anyOne change execute.
	self assert: (self class >> #methodOn:) ast equals: (OCParser parseMethod: (self methodWith: anExpectedCode)).
	self assert: (self perform: #methodOn: with: aCollection) equals: before
]

{ #category : 'helpers' }
ReCollectionProtocolRuleTest >> denyCritiqueOn: aLoop [

	self denyCritiqueOnMethod: (self methodWith: aLoop)
]

{ #category : 'helpers' }
ReCollectionProtocolRuleTest >> denyCritiqueOnMethod: aSourceString [

	self assertEmpty: (self myCritiquesOnMethod: (self class compiler compile: aSourceString))
]

{ #category : 'helpers' }
ReCollectionProtocolRuleTest >> methodWith: aLoop [

	^ 'methodOn: aCollection | result | result := OrderedCollection new. ' , aLoop , '. ^ result'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRewriteWithAddAll [

	self assertRewriteOf: 'aCollection do: [ :e | result add: e ]' is: 'result addAll: aCollection' on: #( 3 1 3 )
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRewriteWithCollect [
	"`collect:` sent to a Set would lose the equal sizes"

	self
		assertRewriteOf: 'aCollection do: [ :e | result add: e size ]'
		is: 'aCollection collect: [ :e | e size ] into: result'
		on: #( 'a' 'b' 'cc' ) asSet
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRewriteWithCollectAndOtherStatements [
	"`collect:` sent to a String would fail, as a String cannot hold numbers"

	self
		assertRewriteOf: 'aCollection do: [ :e | | code | code := e asInteger. result add: code + 1 ]'
		is: 'aCollection collect: [ :e | | code | code := e asInteger. code + 1 ] into: result'
		on: 'abc'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRewriteWithReject [

	self
		assertRewriteOf: 'aCollection do: [ :e | e isString ifFalse: [ result add: e ] ]'
		is: 'aCollection reject: [ :e | e isString ] thenDo: [ :e | result add: e ]'
		on: #( 3 'a' 1 3 )
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRewriteWithSelect [
	"The Set answered by `select:` is smaller, so it could give its elements in another order"

	self
		assertRewriteOf: 'aCollection do: [ :e | e > 30 ifTrue: [ result add: e ] ]'
		is: 'aCollection select: [ :e | e > 30 ] thenDo: [ :e | result add: e ]'
		on: (1 to: 40) asSet
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRule [

	self generateMethod: 'method | set col | set := #(1 2 3). col := OrderedCollection new. set do: [ :number | col add: number ] '.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWhenAddingAnotherValueThanTheTestedOne [

	self denyCritiqueOn: 'aCollection do: [ :e | e isString ifTrue: [ result add: e size ] ]'.
	self denyCritiqueOn: 'aCollection do: [ :e | e isString ifFalse: [ result add: e size ] ]'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWhenTheFilledCollectionCanChange [

	self denyCritiqueOn: 'aCollection do: [ :e | (self at: e) add: e ]'.
	self denyCritiqueOn: 'aCollection do: [ :e | self foo add: e ]'.
	self denyCritiqueOn: 'aCollection do: [ :e | e = 2 ifTrue: [ result := OrderedCollection new ]. result add: e ]'.
	self denyCritiqueOnMethod: 'methodOn: aCollection | result | aCollection do: [ :e | result add: e ]. ^ result'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWhenTheFilledCollectionIsOfAnotherKind [
	"`add:` and `addAll:` of a Dictionary do not do the same, and the class of an argument is not known"

	self denyCritiqueOnMethod:
		'methodOn: aCollection | result | result := Dictionary new. aCollection do: [ :e | result add: e ]. ^ result'.
	self denyCritiqueOnMethod: 'methodOn: aCollection into: result aCollection do: [ :e | result add: e ]'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWhenTheLoopReadsTheFilledCollection [

	self denyCritiqueOn: 'aCollection do: [ :e | (result includes: e) ifFalse: [ result add: e ] ]'.
	self denyCritiqueOn: 'aCollection do: [ :e | result add: result size + e ]'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWhenTheLoopUsesTheIteratedCollection [

	self denyCritiqueOn: 'aCollection do: [ :e | e isString ifTrue: [ aCollection remove: e ]. result add: e ]'.
	self denyCritiqueOn: 'self items do: [ :e | self items removeFirst. e odd ifFalse: [ result add: e ] ]'.
	self denyCritiqueOn: 'self do: [ :e | result add: e size ]'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWhenTheValueOfTheLoopIsUsed [
	"The last statement of a block can be the value of the block"

	self denyCritiqueOn: '(aCollection do: [ :e | result add: e size ]) size'.
	self denyCritiqueOn: 'aCollection do: [ :e | result add: e size ]; yourself'.
	self denyCritiqueOnMethod: 'methodOn: aCollection ^ aCollection notNil ifTrue: [ | result | result := OrderedCollection new. aCollection do: [ :e | result add: e size ] ]'.
	self denyCritiqueOnMethod: 'methodOn: aCollection ^ [ | result | result := OrderedCollection new. aCollection do: [ :e | result add: e size ] ] value'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWithCollect [

	self generateMethod: 'method | set col | set := #(1 2 3). col := set collect: [ :number | number ] '.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWithReturn [

	self denyCritiqueOn: 'aCollection do: [ :e | e > 3 ifTrue: [ ^ nil ]. result add: e ]'
]

{ #category : 'tests' }
ReCollectionProtocolRuleTest >> testRuleNotViolatedWithSelect [

	self generateMethod: 'method | set col | set := #(1 2 3). col := set select: [ :number | number%2 ~= 0] '.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]
