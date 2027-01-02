Class {
	#name : 'ClyFullBrowserTraitVariablesTest',
	#superclass : 'TestCase',
	#instVars : [
		'browser',
		'usedTrait',
		'composedTrait',
		'traitUser',
		'traitUserSubclass'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'running' }
ClyFullBrowserTraitVariablesTest >> setUp [

	| environment |
	super setUp.
	usedTrait := ((Trait << #ClyTraitWithSlotForTest)
		              slots: { #traitVar };
		              package: self temporaryPackageName) install.
	composedTrait := ((Trait << #ClyComposedTraitForTest)
		                  traits: { usedTrait };
		                  slots: { #composedVar };
		                  package: self temporaryPackageName) install.
	traitUser := ((Object << #ClyTraitUserForTest)
		              traits: { usedTrait };
		              slots: { #ownVar };
		              package: self temporaryPackageName) install.
	traitUserSubclass := ((traitUser << #ClyTraitUserSubclassForTest)
		                      slots: { #subclassVar };
		                      package: self temporaryPackageName) install.

	environment := ClyNavigationEnvironment overSystemEnvironment: ClySystemEnvironment currentImage.
	environment detachFromSystem.
	browser := ClyFullBrowserWithoutToolsStub new.
	browser navigationEnvironment: environment.
	browser plugins removeAll.
	browser prepareInitialState
]

{ #category : 'running' }
ClyFullBrowserTraitVariablesTest >> tearDown [

	browser ifNotNil: [
		{
			browser packageView.
			browser classView.
			browser methodGroupView.
			browser methodView } do: [ :each | each dataSource close ] ].
	self packageOrganizer packageNamed: self temporaryPackageName ifPresent: [ :package | package removeFromSystem ].
	super tearDown
]

{ #category : 'helpers' }
ClyFullBrowserTraitVariablesTest >> temporaryPackageName [

	^ 'ClyTraitVariablesForTest'
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testClassSideVariableOfTraitHoldsValueOfUser [

	| variable |
	variable := self variableNamed: #availableAutomatically in: StDebugger class.

	self assert: variable definingClass equals: TDebugger class.
	self assert: variable isLive.
	self assert: variable liveObject equals: StDebugger
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testShowsVariableDefinedInSelectedTrait [

	self assert: (self variablesShownFor: usedTrait) equals: #( traitVar ) asSet
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testShowsVariableOfTraitUsedByClass [

	self assert: (self variablesShownFor: traitUser) equals: #( ownVar traitVar ) asSet
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testShowsVariableOfTraitUsedBySuperclass [

	self assert: (self variablesShownFor: traitUserSubclass) equals: #( subclassVar ownVar traitVar ) asSet
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testShowsVariableOfTraitUsedByTrait [

	self assert: (self variablesShownFor: composedTrait) equals: #( composedVar traitVar ) asSet
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testVariableOfRingClass [

	| ringClass variable |
	ringClass := RGEnvironment new ensureClassNamed: #ClyRingClassForTest.
	ringClass layout: (RGFixedLayout parent: ringClass).
	ringClass layout addSlot: (RGInstanceVariableSlot named: #ringVar parent: ringClass layout).
	variable := self variableNamed: #ringVar in: ringClass.

	self assert: variable definingClass equals: ringClass.
	self assert: (variable isAccessibleFrom: ringClass)
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testVariableOfTraitIsAccessedInMethodOfUser [

	| variable |
	traitUser compile: 'readTraitVar ^ traitVar'.
	traitUser compile: 'readOwnVar ^ ownVar'.
	traitUserSubclass compile: 'readTraitVarToo ^ traitVar'.
	variable := self variableNamed: #traitVar in: traitUser.

	self assert: (variable isAccessedIn: traitUser >> #readTraitVar).
	self assert: (variable isAccessedIn: traitUserSubclass >> #readTraitVarToo).
	self deny: (variable isAccessedIn: traitUser >> #readOwnVar)
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testVariableOfTraitIsDefinedInTrait [

	self assert: (self variableNamed: #ownVar in: traitUser) definingClass equals: traitUser.
	self assert: (self variableNamed: #traitVar in: traitUser) definingClass equals: usedTrait
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testVariableOfTraitIsListedOnceForSeveralUsers [

	| otherUser variables |
	otherUser := ((Object << #ClyOtherTraitUserForTest)
		              traits: { usedTrait };
		              slots: { #first. #second };
		              package: self temporaryPackageName) install.
	variables := ClyAllInstanceVariablesQuery from: (ClyClassScope
		              ofAll: {
			              traitUser.
			              otherUser }
		              in: browser navigationEnvironment).
	variables := (variables withResult: ClyGroupedInstanceVariablesResult withDefaultHierarchy) execute items.

	self assert: (variables count: [ :each | each name asString = 'traitVar' ]) equals: 1
]

{ #category : 'tests' }
ClyFullBrowserTraitVariablesTest >> testVariableSeenFromTraitIsAccessedInMethodOfUser [
	"The group of the trait asks the trait for its variables"

	| variable |
	traitUser compile: 'readTraitVar ^ traitVar'.
	traitUser compile: 'writeTraitVar traitVar := 1'.
	variable := self variableNamed: #traitVar in: usedTrait.

	self assert: (variable isAccessedIn: traitUser >> #readTraitVar).
	self assert: (variable isReadIn: traitUser >> #readTraitVar).
	self deny: (variable isReadIn: traitUser >> #writeTraitVar).
	self assert: (variable isWrittenIn: traitUser >> #writeTraitVar)
]

{ #category : 'helpers' }
ClyFullBrowserTraitVariablesTest >> variableNamed: aName in: aClass [

	| variables |
	variables := OrderedCollection new.
	(ClyClassScope of: aClass) instanceVariablesDo: [ :each | variables add: each ].
	^ variables detect: [ :each | each name = aName ]
]

{ #category : 'helpers' }
ClyFullBrowserTraitVariablesTest >> variablesShownFor: aClass [
	"Names of the variables listed when the variables view is shown for aClass. How they are grouped is not checked."

	| dataSource items |
	browser selectClass: aClass.
	browser switchToVariables.
	dataSource := browser methodGroupView dataSource.
	items := (1 to: dataSource numberOfRows) collect: [ :each | dataSource elementAt: each ].
	^ (items select: [ :each | each type = ClyVariableMethodGroup ] thenCollect: [ :each | each name asSymbol ]) asSet
]
