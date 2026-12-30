"
I test that selecting extended classes in `ClyFullBrowserMorph` keeps the method list scoped to the selected extending package across multi-class selection and instance/class-side switching.
"
Class {
	#name : 'ClyFullBrowserExtensionMethodsTest',
	#superclass : 'TestCase',
	#instVars : [
		'browser',
		'environment',
		'firstClass',
		'secondClass',
		'extendingPackage'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyFullBrowserExtensionMethodsTest >> newClassNamed: aName [

	^ self class classInstaller make: [ :builder |
		  builder
			  name: aName;
			  package: 'ClyExtendedPackageForTest' ]
]

{ #category : 'running' }
ClyFullBrowserExtensionMethodsTest >> setUp [

	super setUp.
	firstClass := self newClassNamed: #ClyExtendedClass1ForTest.
	secondClass := self newClassNamed: #ClyExtendedClass2ForTest.
	extendingPackage := self packageOrganizer ensurePackage: 'ClyExtendingPackageForTest'.
	{ firstClass. secondClass } do: [ :each |
		each compile: 'ownMethod' classified: 'accessing'.
		each compile: 'extensionMethod' classified: '*' , extendingPackage name.
		each classSide compile: 'ownClassMethod' classified: 'accessing'.
		each classSide compile: 'extensionClassMethod' classified: '*' , extendingPackage name ].

	environment := ClyNavigationEnvironment overSystemEnvironment: ClySystemEnvironment currentImage.
	environment detachFromSystem.
	browser := ClyFullBrowserWithoutToolsStub new.
	browser navigationEnvironment: environment.
	browser plugins removeAll.
	browser prepareInitialState.
	browser selectPackage: extendingPackage
]

{ #category : 'helpers' }
ClyFullBrowserExtensionMethodsTest >> shownMethods [

	| dataSource |
	dataSource := browser methodView dataSource.
	^ ((1 to: dataSource numberOfRows) collect: [ :each | (dataSource elementAt: each) actualObject ]) asSet
]

{ #category : 'running' }
ClyFullBrowserExtensionMethodsTest >> tearDown [

	browser ifNotNil: [
		{ browser packageView. browser classView. browser methodGroupView. browser methodView } do: [ :each | each dataSource close ] ].
	#( 'ClyExtendingPackageForTest' 'ClyExtendedPackageForTest' ) do: [ :each |
		self packageOrganizer packageNamed: each ifPresent: [ :package | package removeFromSystem ] ].
	super tearDown
]

{ #category : 'tests' }
ClyFullBrowserExtensionMethodsTest >> testSelectingOneExtendedClassShowsOnlyItsExtensionMethods [

	browser classSelection selectItemsWith: { firstClass }.
	self assert: self shownMethods equals: { firstClass >> #extensionMethod } asSet
]

{ #category : 'tests' }
ClyFullBrowserExtensionMethodsTest >> testSelectingSeveralExtendedClassesShowsOnlyTheirExtensionMethods [

	browser classSelection selectItemsWith: { firstClass. secondClass }.
	self assert: self shownMethods equals: { firstClass >> #extensionMethod. secondClass >> #extensionMethod } asSet
]

{ #category : 'tests' }
ClyFullBrowserExtensionMethodsTest >> testSwitchingToClassSideAndBackShowsOnlyTheExtensionMethods [

	browser classSelection selectItemsWith: { firstClass }.
	browser switchToMetaLevelScope: ClyClassSideScope.
	browser switchToMetaLevelScope: ClyInstanceSideScope.
	self assert: self shownMethods equals: { firstClass >> #extensionMethod } asSet
]

{ #category : 'tests' }
ClyFullBrowserExtensionMethodsTest >> testSwitchingToClassSideDoesNotSelectExtensionGroupWhenOtherProtocolWasSelected [

	browser classSelection selectItemsWith: { firstClass }.
	browser selectMethodGroupNamed: 'accessing'.
	self assert: self shownMethods equals: { firstClass >> #ownMethod } asSet.

	browser switchToMetaLevelScope: ClyClassSideScope.
	self deny: browser isCurrentExtensionMethodGroupSelected.
	self
		assert: self shownMethods
		equals: { firstClass classSide >> #ownClassMethod. firstClass classSide >> #extensionClassMethod } asSet
]

{ #category : 'tests' }
ClyFullBrowserExtensionMethodsTest >> testSwitchingToClassSideShowsOnlyClassSideExtensionMethods [

	browser classSelection selectItemsWith: { firstClass }.
	browser switchToMetaLevelScope: ClyClassSideScope.
	self assert: self shownMethods equals: { firstClass classSide >> #extensionClassMethod } asSet
]
