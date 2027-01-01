"
A ReModifiesCollectionRuleTest is a test class for testing the behavior of ReModifiesCollectionRule
"
Class {
	#name : 'ReModifiesCollectionRuleTest',
	#superclass : 'ReAbstractRuleTestCase',
	#category : 'General-Rules-Tests-Potential Bugs',
	#package : 'General-Rules-Tests',
	#tag : 'Potential Bugs'
}

{ #category : 'helpers' }
ReModifiesCollectionRuleTest >> assertViolationsFor: expressions withSetup: setupCode [

	expressions withIndexDo: [ :expression :index |
		| selector |
		selector := ('method', index asString) asSymbol.
		self generateMethod: selector asString, ' ', setupCode, ' ', expression.
		self
			assert: (self myCritiquesOnMethod: self class >> selector) size = 1
			description: 'Expected violation for: ', expression ]
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWhenModifyingInDetectIfFoundOrIfNone [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col detect: [ :each | each = 1 ] ifFound: [ :each | col remove: each ] ifNone: [ col add: 2 ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWhenModifyingInGroupedByHaving [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col groupedBy: [ :each | each even ] having: [ :group | col add: 2. group size > 1 ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWhenModifyingOtherCollection [

	self generateMethod: 'method | col other | col := #(1 2 3). other := OrderedCollection new. col do: [ :each | other add: each ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWithNestedIteration [

	self generateMethod: 'method | col | col := #(1 2 3). col do: [ :eachOuter | col do: [ :eachInner | eachOuter = eachInner ] ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWhenReplacingAtIteratedIndexOrKey [

	#(
		'col withIndexDo: [ :each :i | col at: i put: each * 10 ]'
		'col doWithIndex: [ :each :i | col at: i put: each + 1 ]'
		'col collectWithIndex: [ :each :i | col at: i put: each + 1. each ]'
		'col withIndexCollect: [ :each :i | col at: i put: each + 1. each ]'
		'dict keysAndValuesDo: [ :k :v | dict at: k put: v * 10 ]'
		'dict keysDo: [ :k | dict at: k put: 0 ]'
	) withIndexDo: [ :expression :index |
		| selector |
		selector := ('safeMethod', index asString) asSymbol.
		self generateMethod: selector asString, ' | col dict | col := #(1 2) copy. dict := Dictionary new. ', expression.
		self
			assert: (self myCritiquesOnMethod: self class >> selector) isEmpty
			description: 'Expected no violation for: ', expression ]
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWithReadAccess [

	self generateMethod: 'method | col | col := #(1 2 3). col do: [ :each | col size ]'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleNotViolatedWithSymbolArgument [

	self generateMethod: 'method | col | col := #(1 2 3). col select: #even'.
	self assertEmpty: (self myCritiquesOnMethod: self class >> #method)
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithAdd [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col do: [ :each | col add: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithBooleanPredicateIterations [

	self
		assertViolationsFor: #(
			'col allSatisfy: [ :each | col add: 1. each > 0 ]'
			'col anySatisfy: [ :each | col removeLast. each = 1 ]'
			'col noneSatisfy: [ :each | col removeFirst. each > 10 ]'
		)
		withSetup: '| col | col := OrderedCollection with: 1.'
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithCascadeModification [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col do: [ :each | col size; remove: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithCombinedIterations [

	self
		assertViolationsFor: #(
			'col collect: [ :each | col add: 1. each ] thenDo: [ :each | each ]'
			'col collect: [ :each | each ] thenDo: [ :each | col add: 1 ]'
			'col collect: [ :each | col removeLast. each ] thenReject: [ :each | each > 1 ]'
			'col collect: [ :each | each ] thenReject: [ :each | col removeLast. each > 1 ]'
			'col collect: [ :each | col removeFirst. each ] thenSelect: [ :each | each > 1 ]'
			'col collect: [ :each | each ] thenSelect: [ :each | col removeFirst. each > 1 ]'
			'col select: [ :each | col add: 1. each even ] thenCollect: [ :each | each ]'
			'col select: [ :each | each even ] thenCollect: [ :each | col add: 1. each ]'
			'col select: [ :each | col removeLast. each even ] thenDo: [ :each | each ]'
			'col select: [ :each | each even ] thenDo: [ :each | col removeLast ]'
			'col reject: [ :each | col removeFirst. each odd ] thenCollect: [ :each | each ]'
			'col reject: [ :each | each odd ] thenCollect: [ :each | col removeFirst. each ]'
			'col reject: [ :each | col add: 1. each odd ] thenDo: [ :each | each ]'
			'col reject: [ :each | each odd ] thenDo: [ :each | col add: 1 ]'
		)
		withSetup: '| col | col := OrderedCollection with: 1.'
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithDictionaryIterations [

	self
		assertViolationsFor: #(
			'dict associationsDo: [ :assoc | dict at: #d put: 4 ]'
			'dict keysDo: [ :key | dict removeKey: key ifAbsent: [ ] ]'
			'dict valuesDo: [ :value | dict at: #new put: value ]'
			'dict keysAndValuesDo: [ :key :value | dict removeKey: key ifAbsent: [ ] ]'
			'dict keysAndValuesDo: [ :key :value | dict at: #other put: value ]'
		)
		withSetup: '| dict | dict := Dictionary new.'
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithFindingAndCountingIterations [

	self
		assertViolationsFor: #(
			'col count: [ :each | col removeFirst. each even ]'
			'col detect: [ :each | col add: 1. each = 1 ]'
			'col detect: [ :each | col removeLast. each = 1 ] ifFound: [ :found | found ]'
			'col detect: [ :each | col removeLast. each = 1 ] ifFound: [ :found | found ] ifNone: [ nil ]'
			'col detect: [ :each | col add: 1. each = 1 ] ifNone: [ nil ]'
			'col detectMax: [ :each | col removeLast. each ]'
			'col detectMin: [ :each | col removeFirst. each ]'
			'col findFirst: [ :each | col add: 1. each = 1 ]'
			'col findLast: [ :each | col removeLast. each even ]'
		)
		withSetup: '| col | col := OrderedCollection with: 1.'
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithLessCommonTraversalIterations [

	self
		assertViolationsFor: #(
			'col collectWithIndex: [ :each :i | col removeLast. each + i ]'
			'col withIndexCollect: [ :each :i | col removeFirst. each + i ]'
			'col flatCollect: [ :each | col add: 1. { each } ]'
			'col flatCollectAsSet: [ :each | col removeLast. { each } ]'
			'col combinations: 2 atATimeDo: [ :combo | col removeLast ]'
			'col permutationsDo: [ :perm | col add: 1 ]'
			'col do: [ :each | col add: 1 ] separatedBy: [ ]'
			'col do: [ :each | each ] separatedBy: [ col add: 1 ]'
			'col do: [ :each | col removeLast ] without: 1'
			'col doWithIndex: [ :each :i | col add: 1 ]'
			'col withIndexDo: [ :each :i | col removeFirst ]'
			'col reverseDo: [ :each | col removeLast ]'
			'col from: 1 to: 2 do: [ :each | col add: 1 ]'
			'col pairsDo: [ :a :b | col removeFirst ]'
			'col with: #(1 2) collect: [ :a :b | col add: 1. a + b ]'
			'col with: #(1 2) do: [ :a :b | col removeLast ]'
			'col reduce: [ :a :b | col add: 1. a + b ]'
			'col fold: [ :a :b | col removeLast. a + b ]'
			'col groupedBy: [ :each | col add: 1. each even ]'
			'col groupedBy: [ :each | col removeFirst. each even ] having: [ :g | g size > 1 ]'
			'col piecesCutWhere: [ :a :b | col removeLast. a > b ]'
			'col removeAllSuchThat: [ :each | col add: 1. each > 1 ]'
		)
		withSetup: '| col | col := OrderedCollection with: 1.'
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithRemove [

	self generateMethod: 'method | col | col := OrderedCollection with: 1. col do: [ :each | col remove: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]

{ #category : 'tests' }
ReModifiesCollectionRuleTest >> testRuleWithRemoveKey [

	self generateMethod: 'method | dict | dict := Dictionary new. dict do: [ :each | dict removeKey: each ]'.
	self assert: (self myCritiquesOnMethod: self class >> #method) size equals: 1
]
