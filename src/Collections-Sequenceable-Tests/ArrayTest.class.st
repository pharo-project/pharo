"
This is the unit test for the class Array. Unit tests are a good way to exercise the functionality of your system in a repeatable and automatic manner. They are therefore recommended if you plan to release anything. For more information, see: 
	- http://www.c2.com/cgi/wiki?UnitTest
	- there is a chapter in the PharoByExample book (http://pharobyexample.org/)	
	- the sunit class category
"
Class {
	#name : 'ArrayTest',
	#superclass : 'CollectionRootTest',
	#traits : 'TEmptySequenceableTest + TSequencedElementAccessTest + TCloneTest + TIncludesWithIdentityCheckTest + TCopyTest + TCreationWithTest + TPutBasicTest + TConvertTest + TOccurrencesForMultiplinessTest + TIterateSequencedReadableTest + TSequencedConcatenationTest + TReplacementSequencedTest + TBeginsEndsWith + TPrintOnSequencedTest + TIndexAccess + TSubCollectionAccess + TConvertAsSetForMultiplinessIdentityTest + TCopyPartOfSequenceable + TCopySequenceableSameContents + TCopySequenceableWithOrWithoutSpecificElements + TCopySequenceableWithReplacement + TIndexAccessForMultipliness + TCopyPartOfSequenceableForMultipliness + TConvertAsSortedTest + TPutTest + TSequencedStructuralEqualityTest + TSortTest + TSetArithmetic + TEnumeratingTest + TSequenceableTruncatedToSize',
	#classTraits : 'TEmptySequenceableTest classTrait + TSequencedElementAccessTest classTrait + TCloneTest classTrait + TIncludesWithIdentityCheckTest classTrait + TCopyTest classTrait + TCreationWithTest classTrait + TPutBasicTest classTrait + TConvertTest classTrait + TOccurrencesForMultiplinessTest classTrait + TIterateSequencedReadableTest classTrait + TSequencedConcatenationTest classTrait + TReplacementSequencedTest classTrait + TBeginsEndsWith classTrait + TPrintOnSequencedTest classTrait + TIndexAccess classTrait + TSubCollectionAccess classTrait + TConvertAsSetForMultiplinessIdentityTest classTrait + TCopyPartOfSequenceable classTrait + TCopySequenceableSameContents classTrait + TCopySequenceableWithOrWithoutSpecificElements classTrait + TCopySequenceableWithReplacement classTrait + TIndexAccessForMultipliness classTrait + TCopyPartOfSequenceableForMultipliness classTrait + TConvertAsSortedTest classTrait + TPutTest classTrait + TSequencedStructuralEqualityTest classTrait + TSortTest classTrait + TSetArithmetic classTrait + TEnumeratingTest classTrait + TSequenceableTruncatedToSize classTrait',
	#instVars : [
		'example1',
		'literalArray',
		'selfEvaluatingArray',
		'nonSEArray1',
		'nonSEarray2',
		'example2',
		'empty',
		'collectResult',
		'withoutEqualElements',
		'withEqualElements',
		'withCharacters',
		'unsortedCollection',
		'sortedInAscendingOrderCollection',
		'collectionNotIncluded',
		'removedCollection',
		'elementInForCopy',
		'elementNotInForCopy',
		'firstIndex',
		'secondIndex',
		'replacementCollection',
		'indexArray',
		'valueArray',
		'nonEmptyMoreThan1Element',
		'subCollectionNotIn',
		'replacementCollectionSameSize',
		'oldSubCollection',
		'collectionOfCollection',
		'collectionOfFloatWithEqualElements',
		'collectionWithoutNil',
		'duplicateElement',
		'collection5Elements',
		'collectionWith4Elements',
		'collectionOfCollectionsOfStrings',
		'collectionOfCollectionsOfInts',
		'simpleCollection',
		'stringCollectionWithSameBeginingAnEnd',
		'collectionOfFloat',
		'recursiveArray'
	],
	#category : 'Collections-Sequenceable-Tests-Base',
	#package : 'Collections-Sequenceable-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
ArrayTest >> aValue [

	^ 33
]

{ #category : 'requirements' }
ArrayTest >> accessCollection [

	^ example1
]

{ #category : 'helpers' }
ArrayTest >> anIndex [

	^ 2
]

{ #category : 'requirements' }
ArrayTest >> anotherElementNotIn [
	^ elementNotInForCopy
]

{ #category : 'requirements' }
ArrayTest >> anotherElementOrAssociationIn [
	" return an element (or an association for Dictionary ) present  in 'collection' "
	^ self collection anyOne
]

{ #category : 'requirements' }
ArrayTest >> anotherElementOrAssociationNotIn [
	" return an element (or an association for Dictionary )not present  in 'collection' "
	^ elementNotInForCopy
]

{ #category : 'helpers' }
ArrayTest >> anotherValue [

	^ 66
]

{ #category : 'asserting' }
ArrayTest >> assertSameContents: aCollection whenConvertedTo: aClass [
	| result |
	result := aCollection perform: ('as' , aClass name) asSymbol.
	self assert: (result class includesBehavior: aClass).
	result do: [ :each | self assert: (aCollection occurrencesOf: each) equals: (result occurrencesOf: each) ].
	self assert: result size equals: aCollection size
]

{ #category : 'coverage' }
ArrayTest >> classToBeTested [

	^ Array
]

{ #category : 'initialization' }
ArrayTest >> collection [

	^ collectionWith4Elements
]

{ #category : 'tests - creation' }
ArrayTest >> collectionClass [
	"Return the class to be used to create instances of the class tested"

	^ Array
]

{ #category : 'requirements' }
ArrayTest >> collectionInForIncluding [
	^ self nonEmpty copyWithoutFirst
]

{ #category : 'requirements' }
ArrayTest >> collectionMoreThan1NoDuplicates [
	" return a collection of size 5 without equal elements"
	^ withoutEqualElements
]

{ #category : 'requirements' }
ArrayTest >> collectionMoreThan5Elements [
" return a collection including at least 5 elements"

	^ collection5Elements
]

{ #category : 'requirements' }
ArrayTest >> collectionNotIncluded [
	^ collectionNotIncluded
]

{ #category : 'requirements' }
ArrayTest >> collectionOfCollectionsOfInts [
	^collectionOfCollectionsOfInts
]

{ #category : 'requirements' }
ArrayTest >> collectionOfCollectionsOfStrings [
	^ collectionOfCollectionsOfStrings
]

{ #category : 'requirements' }
ArrayTest >> collectionOfFloat [
	^ collectionOfFloat
]

{ #category : 'requirements' }
ArrayTest >> collectionWith1TimeSubcollection [
	^ (self oldSubCollection copyWithoutFirst),self oldSubCollection,(self oldSubCollection copyWithoutFirst)
]

{ #category : 'requirements' }
ArrayTest >> collectionWith2TimeSubcollection [
	^ (self oldSubCollection copyWithoutFirst),self oldSubCollection,(self oldSubCollection copyWithoutFirst),self oldSubCollection
]

{ #category : 'requirements' }
ArrayTest >> collectionWith5Elements [

	^ collection5Elements
]

{ #category : 'requirements' }
ArrayTest >> collectionWithCharacters [
	^ withCharacters
]

{ #category : 'requirements' }
ArrayTest >> collectionWithCopyNonIdentical [
	" return a collection that include elements for which 'copy' return a different object (this is not the case of SmallInteger)"
	^ collectionOfCollection
]

{ #category : 'requirements' }
ArrayTest >> collectionWithElementsToRemove [
	^ removedCollection
]

{ #category : 'requirements' }
ArrayTest >> collectionWithEqualElements [
	^ withEqualElements
]

{ #category : 'requirements' }
ArrayTest >> collectionWithNonIdentitySameAtEndAndBegining [
	" return a collection with elements at end and begining equals only with classic equality (they are not the same object).
(others elements of the collection are not equal to those elements)"
	^ stringCollectionWithSameBeginingAnEnd
]

{ #category : 'requirements' }
ArrayTest >> collectionWithSameAtEndAndBegining [
" return a collection with elements at end and begining equals .
(others elements of the collection are not equal to those elements)"
	^ stringCollectionWithSameBeginingAnEnd
]

{ #category : 'requirements' }
ArrayTest >> collectionWithSortableElements [
" return a collection elements that can be sorte ( understanding message ' < '  or ' > ')"
	^ withoutEqualElements
]

{ #category : 'requirements' }
ArrayTest >> collectionWithoutEqualElements [
	^ withoutEqualElements
]

{ #category : 'requirements' }
ArrayTest >> collectionWithoutNilElements [
" return a collection that doesn't includes a nil element  and that doesn't includes equal elements'"
	^ collectionWithoutNil
]

{ #category : 'requirements' }
ArrayTest >> elementInCollectionOfFloat [
	^ collectionOfFloat atRandom
]

{ #category : 'requirements' }
ArrayTest >> elementInForCopy [
	^ elementInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementInForElementAccessing [
" return an element inculded in 'accessCollection '"
	^ self accessCollection anyOne
]

{ #category : 'requirements' }
ArrayTest >> elementInForIncludesTest [

	^ elementInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementInForIndexAccess [
	^ elementInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementInForIndexAccessing [

	^ withoutEqualElements anyOne
]

{ #category : 'requirements' }
ArrayTest >> elementInForOccurrences [
	^ elementInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementInForReplacement [
	^ elementInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementNotIn [
"return an element not included in 'nonEmpty' "

	^ elementNotInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementNotInForCopy [
	^ elementNotInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementNotInForElementAccessing [
" return an element not included in 'accessCollection' "
	^ elementNotInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementNotInForIndexAccessing [

	^elementNotInForCopy
]

{ #category : 'requirements' }
ArrayTest >> elementNotInForOccurrences [
	^ elementNotInForCopy
]

{ #category : 'tests - copying' }
ArrayTest >> elementToAdd [
	^ 55
]

{ #category : 'requirements' }
ArrayTest >> elementTwiceInForOccurrences [
" return an element included exactly two time in # collectionWithEqualElements"
^ duplicateElement
]

{ #category : 'requirements' }
ArrayTest >> elementsCopyNonIdenticalWithoutEqualElements [
	" return a collection that does niot include equal elements ( classic equality )"
	^ collectionOfCollection
]

{ #category : 'initialization' }
ArrayTest >> empty [

	^ empty
]

{ #category : 'tests - iterate' }
ArrayTest >> expectedSizeAfterReject [
	^1
]

{ #category : 'requirements' }
ArrayTest >> firstCollection [
	^example1
]

{ #category : 'requirements' }
ArrayTest >> firstEven [
	"Returns the first even number of #collection"
	^ -2
]

{ #category : 'requirements' }
ArrayTest >> firstIndex [
	^ firstIndex
]

{ #category : 'requirements' }
ArrayTest >> firstOdd [
	"Returns the first odd number of #collection"
	^ 1
]

{ #category : 'requirements' }
ArrayTest >> indexArray [
	^ indexArray
]

{ #category : 'requirements' }
ArrayTest >> indexInForCollectionWithoutDuplicates [
	^ 2
]

{ #category : 'requirements' }
ArrayTest >> indexInNonEmpty [
	"Return an index between bounds of 'nonEmpty'"

	^ 2
]

{ #category : 'requirements' }
ArrayTest >> integerCollection [
	^example1
]

{ #category : 'requirements' }
ArrayTest >> integerCollectionWithoutEqualElements [
	^{1. 2. 6. 5.}
]

{ #category : 'requirements' }
ArrayTest >> moreThan3Elements [
	" return a collection including atLeast 3 elements"
	^ example1
]

{ #category : 'requirements' }
ArrayTest >> moreThan4Elements [

" return a collection including at leat 4 elements"
	^ example1
]

{ #category : 'requirements' }
ArrayTest >> newElement [
	^999
]

{ #category : 'initialization' }
ArrayTest >> nonEmpty [

	^ example1
]

{ #category : 'requirements' }
ArrayTest >> nonEmptyMoreThan1Element [
	^nonEmptyMoreThan1Element
]

{ #category : 'requirements' }
ArrayTest >> oldSubCollection [
	^oldSubCollection
]

{ #category : 'requirements' }
ArrayTest >> replacementCollection [
	^replacementCollection
]

{ #category : 'requirements' }
ArrayTest >> replacementCollectionSameSize [
	^replacementCollectionSameSize
]

{ #category : 'initialization' }
ArrayTest >> result [

	^ collectResult
]

{ #category : 'requirements' }
ArrayTest >> secondCollection [
	^example2
]

{ #category : 'requirements' }
ArrayTest >> secondIndex [
	^ secondIndex
]

{ #category : 'parameters' }
ArrayTest >> selectorToAccessValuePutIn [
	"return the selector of the method that should be invoked to access an element"

	^ #second
]

{ #category : 'running' }
ArrayTest >> setUp [

	super setUp.
	literalArray := #(1 true 3 #four).
	selfEvaluatingArray := { 1. true. (3/4). String loremIpsum. (2 to: 4) . 5 }.
	nonSEArray1 := { 1 . Set with: 1 }.
	nonSEarray2 := { Array binding }.
	example1 := #(1 2 3 4 5) copy.
	indexArray:= {2. 3. 4.}.
	valueArray:={0. 0. 0.}.
	oldSubCollection:= {2. 3. 4.}.
	nonEmptyMoreThan1Element:= example1.
	subCollectionNotIn:= {1. 8. 3.}.
	collectionNotIncluded:= {7. 8. 9.}.
	removedCollection:=  { 2. 4. }.

	example2 := {1. 2. 3/4. 4. 5}.
	collectionWith4Elements := #(1 -2 3 1).
	collectionWithoutNil := #( 1 2 3 4).
	simpleCollection := #( 1 8 3).
	collectionOfCollectionsOfInts := { 1. { 2. 3 }. { 4. { 5. 6} } }.
	collectionOfCollectionsOfStrings:= {{{'foo'}. {'bar'}}. 'zorg'}.
	collectResult := {SmallInteger. SmallInteger. SmallInteger. SmallInteger.}.
	empty := #().
	duplicateElement := 5.2.
	withEqualElements := {1.5. duplicateElement . 6.1. 2.0. duplicateElement .} .
	withoutEqualElements := {1.1. 4.4. 6.5. 2.4. 3.1.}.
	withCharacters := {$a. $x. $d. $c. $m.}.
	unsortedCollection := {1. 2.  8. 5. 6. 7.}.
	sortedInAscendingOrderCollection := {1. 2. 3. 4. 5. 6.}.
	elementInForCopy:= 2.
	elementNotInForCopy:= 9.
	firstIndex:= 2.
	secondIndex:= 4.
	replacementCollection:= {4. 3. 2. 1.}.
	replacementCollectionSameSize := {5. 4. 3.}.
	collectionOfCollection:={'a'. 'b'. 'c'.}.
	collectionOfFloat:={1.5. 5.5. 6.5.}.
	collectionOfFloatWithEqualElements:={1.5. 5.5. 6.5. 1.5}.
	stringCollectionWithSameBeginingAnEnd := {'c'. 's'. 'c' copy}.
	collection5Elements := { 1. 2. 5. 3. 4.}.

	recursiveArray := example1 copy.
	recursiveArray at: 5 put: recursiveArray
]

{ #category : 'requirements' }
ArrayTest >> simpleCollection [
	^simpleCollection
]

{ #category : 'requirements' }
ArrayTest >> sizeCollection [

	^ self collection
]

{ #category : 'requirements' }
ArrayTest >> smallerIndex [
	^ firstIndex -1
]

{ #category : 'requirements' }
ArrayTest >> sortedInAscendingOrderCollection [
	^sortedInAscendingOrderCollection
]

{ #category : 'tests - iterate' }
ArrayTest >> speciesClass [

	^ Array
]

{ #category : 'requirements' }
ArrayTest >> subCollectionNotIn [

	^subCollectionNotIn
]

{ #category : 'tests - fixture' }
ArrayTest >> test0FixtureIncludeTest [
	| anElementIn |
	self nonEmpty.
	self denyEmpty: self nonEmpty.
	self elementNotIn.
	anElementIn := true.
	self nonEmpty detect: [ :each | each = self elementNotIn ] ifNone: [ anElementIn := false ].
	self assert: anElementIn equals: false.
	self anotherElementNotIn.
	anElementIn := true.
	self nonEmpty detect: [ :each | each = self anotherElementNotIn ] ifNone: [ anElementIn := false ].
	self deny: anElementIn.
	self collection.
	self empty.
	self assertEmpty: self empty.
	self collectionOfFloat.
	self collectionOfFloat do: [ :each | self assert: each isFloat ].
	self elementInForIncludesTest.
	anElementIn := true.
	self nonEmpty detect: [ :each | each = self elementInForIncludesTest ] ifNone: [ anElementIn := false ].
	self assert: anElementIn
]

{ #category : 'tests - fixture' }
ArrayTest >> test0FixtureOccurrencesTest [
	self empty.
	self assertEmpty: self empty.
	self nonEmpty.
	self denyEmpty: self nonEmpty.
	self elementInForOccurrences.
	self assert: (self nonEmpty includes: self elementInForOccurrences).
	self elementNotInForOccurrences.
	self deny: (self nonEmpty includes: self elementNotInForOccurrences)
]

{ #category : 'tests - fixture' }
ArrayTest >> test0FixtureTConvertAsSetForMultiplinessTest [
	"a collection ofFloat with equal elements:"

	| res |
	self withEqualElements.
	self withEqualElements do: [ :each | self assert: each isFloat ].
	res := true.
	self withEqualElements detect: [ :each | (self withEqualElements occurrencesOf: each) > 1 ] ifNone: [ res := false ].
	self assert: res.	"a collection of Float without equal elements:"
	res := true.
	self elementsCopyNonIdenticalWithoutEqualElements
		detect: [ :each | (self elementsCopyNonIdenticalWithoutEqualElements occurrencesOf: each) > 1 ]
		ifNone: [ res := false ].
	self deny: res
]

{ #category : 'tests - iterate' }
ArrayTest >> testAnySatisfy [

	self assert: ( self collection anySatisfy: [:each | each = -2]).
	self deny: (self collection anySatisfy: [:each | each isString])
]

{ #category : 'tests - converting' }
ArrayTest >> testAsArrayKeepsIdentity [
	| x y |
	x := #(1 2 3 4 5).
	y := x asArray.
	self assert: y identityHash equals: x identityHash
]

{ #category : 'tests - accessing' }
ArrayTest >> testAtWrap2 [
	| tabTest |
	tabTest := #(5 6 8).
	self assert: (tabTest atWrap: 2) equals: 6.
	self assert: (tabTest atWrap: 7) equals: 5.
	self assert: (tabTest atWrap: 5) equals: 6.
	self assert: (tabTest atWrap: 0) equals: 8.
	self assert: (tabTest atWrap: 1) equals: 5.
	self assert: (tabTest atWrap: -2) equals: 5
]

{ #category : 'tests' }
ArrayTest >> testBeReadOnlyLiteral [
	self assert: Array new beReadOnlyLiteral isReadOnlyObject.
	self assert: (Array with: String new) beReadOnlyLiteral first isReadOnlyObject.
	self deny: (Array with: Object new) first isReadOnlyObject
]

{ #category : 'tests' }
ArrayTest >> testCombinations [
	self assert: #(1 2 3) combinations equals: #(#(1) #(2) #(3) #(1 2) #(1 3) #(2 3) #(1 2 3)).
	self assert: (1 to: 3) combinations equals: #(#(1) #(2) #(3) #(1 2) #(1 3) #(2 3) #(1 2 3))
]

{ #category : 'tests' }
ArrayTest >> testCombinationsTaken [

	self
		assertCollection: (#( 1 2 3 ) combinations: 2)
		hasSameElements: #( #( 1 2 ) #( 1 3 ) #( 2 3 ) ).
	self
		assertCollection: ((1 to: 4) combinations: 3)
		hasSameElements: #( #( 1 2 3 ) #( 1 2 4 ) #( 1 3 4 ) #( 2 3 4 ) )
]

{ #category : 'tests - copy' }
ArrayTest >> testCopyNonEmptyWithoutAllNotIncluded [
]

{ #category : 'tests - enumerating' }
ArrayTest >> testDifferencePreservesOrder [
	| n even odd odd2 |
	n := #(5 3 4).
	even := #(4).
	odd := n difference: even.
	odd2 := n reject: [ :i | i even ].
	self assert: odd equals: odd2
]

{ #category : 'tests - iterate' }
ArrayTest >> testDo [
	| res |
	res := OrderedCollection new.
	self collection do: [ :each | res add: each class ].
	self assert: res asArray equals: self result
]

{ #category : 'tests - iterate' }
ArrayTest >> testDo2 [
	| res |
	res := OrderedCollection new.
	self collection do: [ :each | res add: each class ].
	self assert: res asArray equals: self result
]

{ #category : 'tests - find binary' }
ArrayTest >> testFindBinary [
	self assert: (#(1 3 5 7 11 15 23) findBinary: [ :arg | 1 - arg ]) equals: 1.
	self assert: (#(1 3 5 7 11 15 23) findBinary: [ :arg | 23 - arg ]) equals: 23.
	self assert: (#(1 3 5 7 11 15 23) findBinary: [ :arg | 11 - arg ]) equals: 11.
	self should: [ #(1 3 5 7 11 15 23) findBinary: [ :arg | 8 - arg ] ] raise: NotFound
]

{ #category : 'tests - find binary' }
ArrayTest >> testFindBinaryIfNone [
	self assert: (#(1 3 5 7 11 15 23) findBinary: [ :arg | 11 - arg ] ifNone: [ #none ]) equals: 11.
	self should: (#(1 3 5 7 11 15 23) findBinary: [ :arg | 8 - arg ] ifNone: [ #none ]) = #none
]

{ #category : 'tests - includes' }
ArrayTest >> testIdentityIncludes [
	" test the comportement in presence of elements 'includes' but not 'identityIncludes' "

	" can not be used by collections that can't include elements for wich copy doesn't return another instance "

	| collection element |
	self collectionWithCopyNonIdentical.
	collection := self collectionWithCopyNonIdentical.
	element := collection anyOne copy.	"self assert: (collection includes: element)."
	self deny: (collection identityIncludes: element)
]

{ #category : 'tests - index access' }
ArrayTest >> testIdentityIndexOf [
	| collection element |
	element := self collectionWithCopyNonIdentical anyOne copy.
	self deny: self collectionWithCopyNonIdentical anyOne identicalTo: element.
	collection := self collectionWithCopyNonIdentical copyWith: element.
	self assert: (collection identityIndexOf: element) equals: collection size
]

{ #category : 'tests' }
ArrayTest >> testIsArray [

	self assert: example1 isArray
]

{ #category : 'tests' }
ArrayTest >> testIsSelfEvaluating [

	self assert: selfEvaluatingArray isSelfEvaluating.

	selfEvaluatingArray at: 1 put: Bag new.
	self deny: selfEvaluatingArray isSelfEvaluating.

	self deny: recursiveArray isSelfEvaluating
]

{ #category : 'tests' }
ArrayTest >> testLiteralEqual [

	self deny: (example1 literalEqual: example1 asIntegerArray)
]

{ #category : 'tests' }
ArrayTest >> testMax [

	self assert: example1 max equals: 5
]

{ #category : 'tests' }
ArrayTest >> testMaxWithArgument [

	self assert: (example1 max: [ :each | each + 1 ]) equals: 6
]

{ #category : 'tests' }
ArrayTest >> testMin [

	self assert: example1 min equals: 1
]

{ #category : 'tests' }
ArrayTest >> testMinWithArgument [

	self assert: (example1 min: [ :each | each + 1 ]) equals: 2
]

{ #category : 'tests' }
ArrayTest >> testNewWithSize [
	| array |
	array := Array new: 5.
	self assert: array size equals: 5.
	1 to: 5 do: [ :index | self assert: (array at: index) isNil ]
]

{ #category : 'tests - occurrencesOf' }
ArrayTest >> testOccurrencesOf [
	| result expected |
	result := self nonEmpty occurrencesOf: self elementInForOccurrences.
	expected := 0.
	self nonEmpty do: [ :each | self elementInForOccurrences = each ifTrue: [ expected := expected + 1 ] ].
	self assert: result equals: expected
]

{ #category : 'tests - occurrencesOf' }
ArrayTest >> testOccurrencesOfEmpty [
	| result |
	result := self empty occurrencesOf: self elementInForOccurrences.
	self assert: result equals: 0
]

{ #category : 'tests - occurrencesOf' }
ArrayTest >> testOccurrencesOfNotIn [

	| result |
	result := self empty occurrencesOf: self elementNotInForOccurrences.
	self assert: result equals: 0
]

{ #category : 'tests - arithmetic' }
ArrayTest >> testPremultiply [
	self assert: example1 +* #(2) equals: #(2 4 6 8 10)
]

{ #category : 'tests' }
ArrayTest >> testPrintOn [

	| printed allElementsAsString |
	allElementsAsString := self elements collect: [ :each |
		                       String streamContents: [ :stream |
			                       each printOn: stream ] ].

	printed := String streamContents: [ :stream |
		           self nonEmpty printOn: stream ].

	self
		assert: printed
		equals:
		$# asString , '(' asString , (' ' join: allElementsAsString)
		, ')' asString
]

{ #category : 'tests' }
ArrayTest >> testPrinting [

	self assert: literalArray printString equals: '#(1 true 3 #four)'.
	self assert: collectionOfCollectionsOfInts printString equals: '#(1 #(2 3) #(4 #(5 6)))'.
	self assert: nonSEarray2 printString equals: '{#Array->Array}'.
	self assert: nonSEArray1 printString equals: 'an Array(1 a Set(1))'
]

{ #category : 'tests' }
ArrayTest >> testPrintingRecursive [

	| printStringLimit |
	printStringLimit := 50000. "Max limit"

	self assert: recursiveArray printString size equals: printStringLimit.

	"Indirect recursion"
	recursiveArray at: 1 put: example2.
	example2 at: 1 put: recursiveArray.
	self assert: recursiveArray printString size equals: printStringLimit
]

{ #category : 'tests' }
ArrayTest >> testSelfEvaluating [

	self assert: selfEvaluatingArray isSelfEvaluating.
	self assert: literalArray equals: (OpalEvaluator new evaluate: literalArray printString).
	self assert: selfEvaluatingArray equals: (OpalEvaluator new evaluate: selfEvaluatingArray printString).

	self deny: recursiveArray isSelfEvaluating.
	self deny: nonSEArray1 isSelfEvaluating
]

{ #category : 'tests' }
ArrayTest >> testSelfEvaluatingComplexCase [

	| complexArray restoredArray |
	complexArray := {
		                1.
		                true.
		                false.
		                nil.
		                #a.
		                'a'.
		                $a.
		                Float pi.
		                Float halfPi.
		                (4 / 5).
		                Float infinity negated.
		                (1 @ 2).
		                (0 @ 0 extent: 1 @ 1).
		                ('hola' -> 0).
		                Object.
		                Object class }.
	complexArray := complexArray copyWith: complexArray.
	self assert: complexArray isSelfEvaluating.

	restoredArray := OpalEvaluator new evaluate:
		                 complexArray printString.
	self assert: restoredArray equals: complexArray
]

{ #category : 'tests' }
ArrayTest >> testShouldBePrintedAsLiteral [

	self assert: empty shouldBePrintedAsLiteral.
	self assert: literalArray shouldBePrintedAsLiteral.

	self deny: (literalArray copyWith: 3/4) shouldBePrintedAsLiteral.
	self deny: recursiveArray shouldBePrintedAsLiteral
]

{ #category : 'tests - shuffling' }
ArrayTest >> testShuffleBy [

	| base random shuffleByResult |
	base := #(1 2 3 4 5) copy.
	random := (Random seed: 42).
	shuffleByResult := #(1 2 5 4 3) copy.

	self assert: ((base shuffleBy: random) hasEqualElements: shuffleByResult)
]

{ #category : 'tests - shuffling' }
ArrayTest >> testShuffleChangeOrder [

	| array shuffled |
	array := #( 1 2 3 4 5).
	shuffled := array copy shuffle.
	array do: [ :e | self assert: (shuffled includes: e) ]
]

{ #category : 'tests - shuffling' }
ArrayTest >> testShuffleModifyTheReceiver [

	| array shuffled |
	array := #( 1 2 3 4 5) copy.
	shuffled := array shuffle.
	self assert: array == shuffled
]

{ #category : 'tests - arithmetic' }
ArrayTest >> testSumNumberItemsWithoutBlock [

	self assert: #() sumNumbers equals: 0.

	self assert: #(1 2 3) sumNumbers equals: 6
]

{ #category : 'tests - creation' }
ArrayTest >> testWithAllOfCollectionWithoutIndexes [

	{ #( 5 3 200 7 ) asSet. #( 5 3 3 200 ) asBag. { (#a -> 5). (#b -> 200) } asDictionary } do: [ :collection |
		{ Array. ByteArray. WeakArray. IntegerArray } do: [ :class |
			self
				assert: (class withAll: collection) asOrderedCollection
				equals: (OrderedCollection withAll: collection) ] ]
]

{ #category : 'tests - creation' }
ArrayTest >> testWithAllOfDictionaryWithIndexesAsKeys [

	| dictionary |
	dictionary := OrderedDictionary newFrom: { (2 -> #b). (1 -> #a) }.
	self assert: (Array withAll: dictionary) equals: #( a b )
]

{ #category : 'requirements' }
ArrayTest >> unsortedCollection [
	^unsortedCollection
]

{ #category : 'parameters' }
ArrayTest >> valuePutIn [
	"the value that we will put in the non empty collection"

	^ 2
]

{ #category : 'requirements' }
ArrayTest >> withEqualElements [
	" return a collection of float including equal elements (classic equality)"
	^ collectionOfFloatWithEqualElements
]
