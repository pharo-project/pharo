Class {
	#name : 'TraitTestCase',
	#superclass : 'AbstractTraitsOnPreparedModelTest',
	#instVars : [
		'c9',
		'c10',
		'c11',
		't7',
		't8',
		't9',
		't10'
	],
	#category : 'Traits-Tests',
	#package : 'Traits-Tests'
}

{ #category : 'accessing' }
TraitTestCase >> c10 [
	^c10
]

{ #category : 'accessing' }
TraitTestCase >> c10: anObject [
	^c10 := anObject
]

{ #category : 'accessing' }
TraitTestCase >> c11 [
	^c11
]

{ #category : 'accessing' }
TraitTestCase >> c11: anObject [
	^c11 := anObject
]

{ #category : 'accessing' }
TraitTestCase >> c9 [
	^c9
]

{ #category : 'accessing' }
TraitTestCase >> c9: anObject [
	^c9 := anObject
]

{ #category : 'running' }
TraitTestCase >> setUp [

	super setUp.

	self t7: (self newTrait: #T7 traits: {  }).
	self t8: (self newTrait: #T8 traits: {  }).
	self t10: (self newTrait: #T10 traits: {  }).
	self t9: (self newTrait: #T9 traits: { self t10 }).

	self c9: (self newClass: #C9 superclass: Object traits: self t7).
	self c10: (self newClass: #C10 superclass: self c9 traits: self t8).
	self c11: (self newClass: #C11 superclass: self c10 traits: self t9)
]

{ #category : 'accessing' }
TraitTestCase >> t10 [
	^t10
]

{ #category : 'accessing' }
TraitTestCase >> t10: anObject [
	^t10 := anObject
]

{ #category : 'accessing' }
TraitTestCase >> t7 [
	^t7
]

{ #category : 'accessing' }
TraitTestCase >> t7: anObject [
	^t7 := anObject
]

{ #category : 'accessing' }
TraitTestCase >> t8 [
	^t8
]

{ #category : 'accessing' }
TraitTestCase >> t8: anObject [
	^t8 := anObject
]

{ #category : 'accessing' }
TraitTestCase >> t9 [
	^t9
]

{ #category : 'accessing' }
TraitTestCase >> t9: anObject [
	^t9 := anObject
]

{ #category : 'tests' }
TraitTestCase >> testAddAndRemoveMethodsFromSubtraits [
	| aC2 |
	<ignoreNotImplementedSelectors: #(m51)>
	aC2 := self c2 new.
	self assert: aC2 m51.
	self t5 removeSelector: #m51.
	self should: [ aC2 m51 ] raise: MessageNotUnderstood.
	self t1 compile: 'foo ^true'.
	self deny: aC2 foo.
	self t1 compile: 'm51 ^self'.
	aC2 m51.
	self assert: aC2 m51 identicalTo: aC2
]

{ #category : 'tests' }
TraitTestCase >> testAddAndRemoveMethodsInClassOrTrait [
	| aC2 |
	<ignoreNotImplementedSelectors: #(m51)>
	aC2 := self c2 new.
	self assert: aC2 m51.
	self c2 compile: 'm51 ^123'.
	self assert: aC2 m51 equals: 123.
	self c2 removeSelector: #m51.
	aC2 m51.
	self assert: aC2 m51.
	self t4 removeSelector: #m11.
	self assert: (self t4 includesSelector: #m11)
]

{ #category : 'tests' }
TraitTestCase >> testAllClassVarNames [
	self assertEmpty: self t1 allClassVarNames
]

{ #category : 'tests' }
TraitTestCase >> testCompositionCopy [

	self assert: (self t1 + self t2) allTraits
				equals: (self t1 + self t2) copyTraitExpression allTraits.
	self assert: (self t1 classTrait + self t2 classTrait) allTraits
				equals: (self t1 classTrait + self t2 classTrait) copyTraitExpression allTraits.
	self assert: self t6 traitComposition allTraits
				equals: self t6 traitComposition copyTraitExpression allTraits.
	self assert: (self t6 asTraitComposition copyTraitExpression allTraits
				includesAll: { (self t1). (self t2). (self t6) })
]

{ #category : 'tests' }
TraitTestCase >> testIsRootInEnvironment [
	self assert: self t1 isRootInEnvironment.
	self assert: self t2 isRootInEnvironment
]

{ #category : 'tests' }
TraitTestCase >> testMarkerMethods [
	self t1 compile: 'm1 self foo bar'.
	self assert: (self t1 >> #m1) markerOrNil isNil.

	self t1 compile: 'm2 self explicitRequirement'.
	self assert: (self t1 >> #m2) markerOrNil identicalTo: #explicitRequirement
]

{ #category : 'tests' }
TraitTestCase >> testPrinting [

	self assertPrints: (ClassDefinitionPrinter oldPharo for: self t6) definitionString like: 'Trait named: #T6
	uses: T1 + (T2 @ {#m22Alias->#m22})
	instanceVariableNames:''''
	package: ''' , self packageNameForTests , ''''
]

{ #category : 'tests' }
TraitTestCase >> testPrintingClassSide [

	self
		assertPrints: (ClassDefinitionPrinter oldPharo for: self t6 classSide) definitionString like: 'T6 classTrait
	uses: T1 classTrait + T2 classTrait
	instanceVariableNames: '''''
]

{ #category : 'tests' }
TraitTestCase >> testRequiredMethodDoesNotHideProvidedMethod [

	self t1 compile: 'm self subclassResponsibility'.
	self t2 compile: 'm ^true'.
	self deny: self t4 >> #m identicalTo: self t2 >> #m.
	self assert: self c2 new m.
	self t2 removeSelector: #m.
	self deny: self t5 >> #m identicalTo: self t1 >> #m.
	self should: [ self c2 new m ] raise: Error
]

{ #category : 'tests' }
TraitTestCase >> testTraitCompositionRespectsParenthesis [
	self t1 compile: 'method ^1234'.
	self t2 compile: 'method ^4'.
	self c1 setTraitComposition: self t1 + self t2 - #method.
	self should: [ self c1 new method ] raise: MessageNotUnderstood.
	self c1 setTraitComposition: self t1 + (self t2 - #method).
	self c1 new method.
	self assert: self c1 new method equals: 1234
]

{ #category : 'tests' }
TraitTestCase >> testUsers [
	self assert: self t1 traitUsers size equals: 3.
	self assert: (self t1 traitUsers includesAll: {self t4 . self t5 . self t6}).
	self assertEmpty: self t3 traitUsers.
	self assert: self t5 traitUsers size equals: 1.
	self assert: self t5 traitUsers anyOne equals: self c2.
	self c2 setTraitComposition: self t1 + self t5.
	self assert: self t5 traitUsers size equals: 1.
	self assert: self t5 traitUsers anyOne equals: self c2.
	self c2 setTraitComposition: self t2 asTraitComposition.
	self assertEmpty: self t5 traitUsers
]

{ #category : 'tests' }
TraitTestCase >> testUsersWithClassChanges [
	"This documents bug http://code.google.com/p/pharo/issues/detail?id=443"

	"self debug: #testUsersWithClassChanges"

	self c2 setTraitComposition: self t5 asTraitComposition.
	self assert: self t5 traitUsers size equals: 1.
	self assert: self t5 classSide traitUsers size equals: 1.
	self assert: self c2 traits size equals: 1.
	self assert: self c2 class traits size equals: 1.

	"Change class definition"
	self c2 addInstVarNamed: 'foo'.
	self assert: self t5 traitUsers size equals: 1.
	self assert: self t5 classSide traitUsers size equals: 1.
	self assert: self c2 traits size equals: 1.
	self assert: self c2 class traits size equals: 1.

	"Change metaclass definition"
	self c2 class instanceVariableNames: 'bar'.
	self assert: self t5 traitUsers size equals: 1.
	self assert: self t5 classSide traitUsers size equals: 1.
	self assert: self c2 traits size equals: 1.
	self assert: self c2 class traits size equals: 1
]
