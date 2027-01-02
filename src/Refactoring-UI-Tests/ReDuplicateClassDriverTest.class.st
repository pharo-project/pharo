Class {
	#name : 'ReDuplicateClassDriverTest',
	#superclass : 'ReDriverTest',
	#instVars : [
		'testingEnvironment'
	],
	#category : 'Refactoring-UI-Tests-Driver',
	#package : 'Refactoring-UI-Tests',
	#tag : 'Driver'
}

{ #category : 'tests' }
ReDuplicateClassDriverTest >> newName [

	^ #ReClassCopiedToBeDeleted
]

{ #category : 'tests' }
ReDuplicateClassDriverTest >> setUpMocksOn: driver [

	| dialog requestClass selectedSuperclass |
	selectedSuperclass := MockObject new.
	selectedSuperclass on: #name respond: ReExampleWithEqualAndHash superclass name.

	dialog := MockObject new.
	dialog
		on: #window respond: SpDialogWindowPresenter new beOk;
		on: #selectedSuperclass respond: selectedSuperclass;
		on:	 #newClassName respond: #ReClassCopiedToBeDeleted;
		on: #packageName respond: #SomePackage;
		on: #isCancelled respond: true;
		on: #openModal respond: dialog;
		on: #packageName respond: #SomePackage.
	driver requestDialog: dialog.
	
	requestClass := MockObject new.
	requestClass
		on: #withChanges:scopes: respond: dialog;
		on: #application: respond: dialog;
		on: #refactoring: respond: dialog;
		on: #openModal respond: dialog.		
	driver previewPresenterClass: requestClass.
]

{ #category : 'running' }
ReDuplicateClassDriverTest >> tearDown [ 

	(testingEnvironment isNotNil and: [ testingEnvironment classNames includes: self newName ])
		ifTrue: [ testingEnvironment removeClass: self newName ].
	super tearDown.
]

{ #category : 'tests' }
ReDuplicateClassDriverTest >> testDuplicateClass [
	| driver rbClass driverChanges methodChanges classAddition |
	
	testingEnvironment := RBClassEnvironment classes: {
			                      ReExampleWithEqualAndHash.
			                      ReExampleWithEqualAndHash superclass }.
	
	driver := ReDuplicateClassDriver className: ReExampleWithEqualAndHash name.

	self setUpMocksOn: driver.

	driver scopes: { testingEnvironment }.
	rbClass := testingEnvironment classes anyOne.

	driver runRefactoring.
	driverChanges := driver refactoring changes.
	self assert: driverChanges changes size equals: 6.

	methodChanges := driverChanges changes select: [ :amc |
		                 amc isKindOf: ReAddMethodChange ].
	self
		assert: (methodChanges select: [ :mc |
				 mc selector = #hash or: [ mc selector = #= ] ]) size
		equals: 2.

	classAddition := driverChanges changes detect: [ :c |
		                 c isKindOf: ReAddClassChange ].
	self
		assert: (classAddition builder slots collect: [ :each | each name ] as: Array)
		equals: #( #instVar1 #instVar2 )
]

{ #category : 'tests' }
ReDuplicateClassDriverTest >> testDuplicateClassDialogStartsOnTheSuperclassOfTheClass [
	"Array makes ArrayedCollection the first superclass of the list"

	| driver |
	testingEnvironment := RBClassEnvironment classes: {
		                      ReExampleFirstSubclass.
		                      ReExampleFirstSubclass superclass.
		                      Array }.
	driver := ReDuplicateClassDriver className: ReExampleFirstSubclass name.
	driver scopes: { testingEnvironment }.

	self assert: driver newRequestClassDialog selectedSuperclass equals: ReExampleFirstSubclass superclass
]

{ #category : 'tests' }
ReDuplicateClassDriverTest >> testDuplicateClassInIncompleteModelFails [

	| driver |
	testingEnvironment := RBClassEnvironment classes: { ReExampleWithEqualAndHash }.
	driver := ReDuplicateClassDriver className: ReExampleWithEqualAndHash name.

	self setUpMocksOn: driver.

	driver informDialog: StInformDialogMock new.
	driver application: StApplicationForRefactorDriverMock new.
	driver scopes: { testingEnvironment }.
	driver runRefactoring.
	self assert: (driver application shownMessage includesSubstring: 'missing from the model')
]

{ #category : 'tests' }
ReDuplicateClassDriverTest >> testDuplicateClassWithTrait [

	| driver rbClass driverChanges methodChanges classAddition |
	testingEnvironment := RBClassEnvironment classes: {
			                      ReExampleWithTrait.
			                      ReExampleWithTrait superclass }.
	driver := ReDuplicateClassDriver className:
		          ReExampleWithTrait name.

	self setUpMocksOn: driver.

	driver scopes: { testingEnvironment }.
	rbClass := testingEnvironment classes anyOne.

	driver runRefactoring.
	driverChanges := driver refactoring changes.
	self assert: driverChanges changes size equals: 4.

	methodChanges := driverChanges changes select: [ :amc |
		                 amc isKindOf: ReAddMethodChange ].
	self
		assert: (methodChanges select: [ :mc |
				 mc selector = #hash or: [ mc selector = #= ] ]) size
		equals: 2.

	classAddition := driverChanges changes detect: [ :c |
		                 c isKindOf: ReAddClassChange ].
	self
		assert: classAddition traitComposition asString
		equals: ReExampleWithTrait traitCompositionString.
	self
		assert: (classAddition builder slots collect: [ :each | each name ] as: Array)
		equals: #( #instVar1 )
]

{ #category : 'tests' }
ReDuplicateClassDriverTest >> testDuplicateClassWithoutTagDoesNotCrash [

	| driver dialog |
	testingEnvironment := RBClassEnvironment classes: {
		                      ReExampleFirstSubclass.
		                      ReExampleFirstSubclass superclass }.

	driver := ReDuplicateClassDriver className: ReExampleFirstSubclass name.
	driver scopes: { testingEnvironment }.

	self
		shouldnt: [ dialog := driver newRequestClassDialog ]
		raise: NotFound.
	self assert: dialog isNotNil
]

{ #category : 'tests' }
ReDuplicateClassDriverTest >> testDuplicateTraitDialogStartsOnASuperclass [
	"A trait has no superclass: the list keeps its first one, which Duplicate Class ignores for a trait"

	| driver |
	testingEnvironment := RBClassEnvironment classes: {
		                      TReExample.
		                      Object }.
	driver := ReDuplicateClassDriver className: TReExample name.
	driver scopes: { testingEnvironment }.

	self assert: driver newRequestClassDialog selectedSuperclass isNotNil
]
