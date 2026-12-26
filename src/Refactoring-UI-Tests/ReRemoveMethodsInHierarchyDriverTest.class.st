Class {
	#name : 'ReRemoveMethodsInHierarchyDriverTest',
	#superclass : 'ReDriverTest',
	#instVars : [
		'model',
		'driver'
	],
	#category : 'Refactoring-UI-Tests-Driver',
	#package : 'Refactoring-UI-Tests',
	#tag : 'Driver'
}

{ #category : 'helpers' }
ReRemoveMethodsInHierarchyDriverTest >> assertRemoved: aCollectionOfMethodNames [

	self
		assertCollection: (driver refactoring model changes changes collect: [ :change | change changeClassName , '>>' , change selector ])
		hasSameElements: aCollectionOfMethodNames
]

{ #category : 'helpers' }
ReRemoveMethodsInHierarchyDriverTest >> defineClass: aName superclass: aSuperclassName methods: aCollectionOfSources [

	model defineClass: [ :aBuilder |
			aBuilder
				superclassName: aSuperclassName;
				name: aName;
				package: #'Refactory-Test data' ].
	aCollectionOfSources do: [ :source | (model classNamed: aName) compile: source classified: #( #accessing ) ]
]

{ #category : 'running' }
ReRemoveMethodsInHierarchyDriverTest >> runDriverOn: aCollectionOfClassNamesAndSelectors [
	"The dialogs are mocks. Selecting nothing in the dialog of the breaking changes is like closing it."

	| environment |
	environment := RBPackageEnvironment packageName: 'Refactoring-DataForTesting'.
	driver := ReRemoveMethodsInHierarchyDriver new
		          scopes: { environment }
		          methods: (aCollectionOfClassNamesAndSelectors collect: [ :pair | (model classNamed: pair key) methodFor: pair value ]);
		          model: model;
		          yourself.
	self setUpDriver: driver.
	model changes changes removeAll.
	driver runRefactoring
]

{ #category : 'running' }
ReRemoveMethodsInHierarchyDriverTest >> setUp [

	super setUp.
	model := RBNamespace onEnvironment: (RBPackageEnvironment packageName: 'Refactoring-DataForTesting').
	self
		defineClass: #ReRoot superclass: #Object methods: #( 'unused ^ 1' 'used ^ 1' 'callsSuper ^ super callsSuper' );
		defineClass: #ReMiddle superclass: #ReRoot methods: #( 'unused ^ 2' 'callsSuper ^ super callsSuper' );
		defineClass: #ReLeaf superclass: #ReMiddle methods: #( 'unused ^ super unused' 'used ^ 3' );
		defineClass: #ReClient superclass: #Object methods: #( 'client ^ ReLeaf new used' )
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testMethodsOnlyCallingSuperAreRemovedWithoutWarning [

	self shouldnt: [ self runDriverOn: { (#ReRoot -> #callsSuper) } ] raise: RBRefactoringWarning.

	self assertRemoved: #( 'ReRoot>>callsSuper' 'ReMiddle>>callsSuper' )
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testOverridesOutOfTheScopeAreRemoved [
	"#msg4 is defined in RBSharedPoolForTestData and in its two subclasses, but only the first class is in the scope."

	| preview |
	driver := ReRemoveMethodsInHierarchyDriver new
		          scopes: { (RBClassEnvironment classes: { RBSharedPoolForTestData }) }
		          methods: { (RBSharedPoolForTestData >> #msg4) }.
	driver configureRefactoring.
	preview := StRefactoringPreviewPresenter withChanges: driver changes scopes: driver scopes.

	self assert: driver refactoring changes changes size equals: 3.
	driver refactoring changes changes do: [ :change | self assert: (preview isChangeSelected: change) ]
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testRemoveUnusedMethodAlsoRemovesTheOverrides [

	self shouldnt: [ self runDriverOn: { (#ReRoot -> #unused) } ] raise: RBRefactoringWarning.

	self assertRemoved: #( 'ReRoot>>unused' 'ReMiddle>>unused' 'ReLeaf>>unused' )
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testRemoveUsedMethodAsksBeforeRemoving [

	self runDriverOn: { (#ReRoot -> #used) }.

	self assertRemoved: #(  ).
	self assert: driver breakingChoices size equals: 3
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testRemoveUsedMethodWhenTheUserChoosesToRemoveIt [

	self runDriverOn: { (#ReRoot -> #used) }.
	self shouldnt: [ driver breakingChoices first action ] raise: RBRefactoringWarning.

	self assertRemoved: #( 'ReRoot>>used' 'ReLeaf>>used' )
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testSelectingAMethodAndItsOverrideCountsEachSenderOnce [

	self runDriverOn: {
			(#ReRoot -> #used).
			(#ReLeaf -> #used) }.

	self assert: driver refactoring preconditionHaveNoSenders violators size equals: 1
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testSelectingMethodsOfDifferentClasses [

	self runDriverOn: {
			(#ReMiddle -> #unused).
			(#ReRoot -> #callsSuper) }.

	self assertRemoved: #( 'ReMiddle>>unused' 'ReLeaf>>unused' 'ReRoot>>callsSuper' 'ReMiddle>>callsSuper' )
]

{ #category : 'tests' }
ReRemoveMethodsInHierarchyDriverTest >> testSenderWithTheSameSelectorInAnotherClassIsFound [

	self defineClass: #ReDelegator superclass: #Object methods: #( 'unused ^ ReLeaf new unused' ).

	self runDriverOn: { (#ReRoot -> #unused) }.

	self assertRemoved: #(  ).
	self assert: driver refactoring preconditionHaveNoSenders violators size equals: 1
]
