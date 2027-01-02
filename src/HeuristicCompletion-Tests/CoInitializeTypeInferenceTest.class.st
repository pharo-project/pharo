Class {
	#name : 'CoInitializeTypeInferenceTest',
	#superclass : 'TestCase',
	#category : 'HeuristicCompletion-Tests-Core',
	#package : 'HeuristicCompletion-Tests',
	#tag : 'Core'
}

{ #category : 'tests' }
CoInitializeTypeInferenceTest >> testInferInstanceVariableNotUsedInInitializeHasNoType [

	| types |
	types := CoTypeInferencer new
		inferFrom: (CoMockClass new
			methodAt: #initialize put: (CoMockMethod new
				source: 'initialize
					a := 1'
				yourself);
			instanceVariables: #(a b c);
			yourself);
		variables.

	self assert: (types at: #b) isEmpty
]

{ #category : 'tests' }
CoInitializeTypeInferenceTest >> testInferInstanceVariableUsedInInitialize [

	| types |
	types := CoTypeInferencer new
		inferFrom: (CoMockClass new
			methodAt: #initialize put: (CoMockMethod new
				source: 'initialize
					a := 1'
				yourself);
			instanceVariables: #(a b c);
			yourself);
		variables.

	self assertCollection: (types at: #a) hasSameElements: { SmallInteger }
]

{ #category : 'tests' }
CoInitializeTypeInferenceTest >> testInferUndefinedInstanceVariableUsedInInitialize [

	| types |
	types := CoTypeInferencer new
		inferFrom: (CoMockClass new
			methodAt: #initialize put: (CoMockMethod new
				source: 'initialize
					a'
				yourself);
			instanceVariables: #();
			yourself);
		variables.

	self assertCollection: (types at: #a) hasSameElements: Set new
]

{ #category : 'tests' }
CoInitializeTypeInferenceTest >> testInferVariablesWithNoInitializeFindsNoTypes [

	| types |
	types := CoTypeInferencer new
		inferFrom: (CoMockClass new
			instanceVariables: #(a b c);
			yourself);
		variables.

	self assert: (types values allSatisfy: [ :e | e isEmpty ])
]

{ #category : 'tests' }
CoInitializeTypeInferenceTest >> testLazyGetterAndByteArrayInferenceHonorsSelector [

	| mockClass itemsMethod types |
	mockClass := CoMockClass new.
	mockClass superclass: Object.
	mockClass instanceVariables: #( items payload ).
	itemsMethod := CoMockMethod new
		               source: 'items ^ items ifNil: [ items := OrderedCollection new ]';
		               methodClass: mockClass;
		               yourself.
	itemsMethod ast doSemanticAnalysis.
	mockClass
		methodAt: #initialize
		put: ((CoMockMethod new source: 'initialize super initialize'; yourself)
			methodClass: mockClass;
			yourself).
	mockClass methodAt: #items put: itemsMethod.
	mockClass
		methodAt: #payload
		put: ((CoMockMethod new source: 'payload ^ payload ifNil: [ payload := #[ 1 2 3 ] ]'; yourself)
			methodClass: mockClass;
			yourself).

	types := CoTypeInferencer new
		         inferFrom: mockClass;
		         variables.
	self assertCollection: (types at: #items) hasSameElements: { OrderedCollection }.
	self assertCollection: (types at: #payload) hasSameElements: { ByteArray }
]

{ #category : 'tests' }
CoInitializeTypeInferenceTest >> testRecursiveInitializeAndRootSuperDoNotLoopOrCrash [

	| mockClass types |
	mockClass := CoMockClass new.
	mockClass instanceVariables: #( count ).
	mockClass
		methodAt: #initialize
		put: ((CoMockMethod new
				  source: 'initialize
					super initialize.
					count := 0.
					self initialize';
				  yourself)
			 methodClass: mockClass;
			 yourself).

	types := CoTypeInferencer new
		         inferFrom: mockClass;
		         variables.
	self assertCollection: (types at: #count) hasSameElements: { SmallInteger }
]
