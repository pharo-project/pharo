Class {
	#name : 'ClyMethodGroupDecorationTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> colorMeaningOf: aMethodGroup [

	^ (self decorationOf: aMethodGroup) colorMeaning
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> decoratedCellOf: aMethodGroup [

	| cell |
	cell := ClyRecordingItemCellMorph new.
	ClyGroupItemTableDecorator decorateMainTableCell: cell of: (self itemOf: aMethodGroup).
	^ cell
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> decorationOf: aMethodGroup [
	"The method group pane decorates its rows this way"

	^ ClyGroupItemTableDecorator decorationOf: (self itemOf: aMethodGroup)
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> definitionIconNameOf: aMethodGroup [

	^ (self decorationOf: aMethodGroup) definitionIconName
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> groupNamed: aString in: aClassScope [

	^ (self groupsShownIn: aClassScope) detect: [ :each | each name = aString ]
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> groupNamed: aString of: aClass [

	^ (self groupsShownFor: aClass) detect: [ :each | each name = aString ]
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> groupsShownFor: aClass [
	"Answer the method groups the browser shows for aClass. Some providers always build their group, and the class scope keeps it only when a method of aClass belongs to it"

	^ self groupsShownIn: (ClyClassScope of: aClass in: ClyNavigationEnvironment currentImage)
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> groupsShownIn: aClassScope [

	| groups |
	groups := OrderedCollection new.
	aClassScope methodGroupsDo: [ :each | groups add: each ].
	^ groups
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> itemOf: aMethodGroup [

	^ ClyDataSourceItem new browserItem: (ClyBrowserItem named: aMethodGroup name with: aMethodGroup)
]

{ #category : 'running' }
ClyMethodGroupDecorationTest >> setUp [

	super setUp.
	ClyClassWithUndeclares installMethodsWithUndeclares
]

{ #category : 'running' }
ClyMethodGroupDecorationTest >> tearDown [

	ClyClassWithUndeclares removeMethodsWithUndeclares.
	super tearDown
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testCellShowsTheDecorationOfTheGroup [
	| cell |
	cell := self decoratedCellOf: (self groupNamed: 'undeclared' of: ClyClassWithUndeclares).
	self assert: cell allIconNames asArray equals: #( #smallDebug ).
	self assert: cell label color equals: Color red
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testClassSideIsBold [
	| classSide classSideGroup |
	classSide := ClyClassSideScope of: ClyClass1FromP1Mock in: ClyNavigationEnvironment currentImage.
	classSideGroup := self groupNamed: 'class side' in: classSide.
	self assert: (self decorationOf: classSideGroup) isBold
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testDeprecatedIsStruckOut [

	self assert: (self decorationOf: (self groupNamed: 'deprecated' of: ClyClassWithDeprecatedMethods)) isStruckOut
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testExtensionsHaveTheExtensionIcon [

	self assert: (self definitionIconNameOf: (self groupNamed: 'extensions' of: ClySubclassLOfClass0FromPExtendedByP1Mock)) equals: #protocolExtension
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testFFIHasItsIcon [

	self assert: (self definitionIconNameOf: (self groupNamed: 'ffi calls' of: ClyClassWithFFIMethods)) equals: #recoverLostChanges
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testFlagsHaveTheFlagIcon [

	self assert: (self definitionIconNameOf: (self groupNamed: 'flags' of: ClyClassWithFlags)) equals: #flag
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testGroupThatCannotBeEditedIsComputed [
	| ffiGroup |
	ffiGroup := self groupNamed: 'ffi calls' of: ClyClassWithFFIMethods.
	self assert: (self colorMeaningOf: ffiGroup) equals: #computed
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testInitializationProtocolHasTheProtectedIcon [

	self assert: (self definitionIconNameOf: (self groupNamed: 'initialization' of: ClyClassWithProtectedProtocolsMock)) equals: #protocolProtected
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testInstanceSideIsNotBold [
	| instanceSide instanceSideGroup |
	instanceSide := ClyInstanceSideScope of: ClyClass1FromP1Mock in: ClyNavigationEnvironment currentImage.
	instanceSideGroup := self groupNamed: 'instance side' in: instanceSide.
	self deny: (self decorationOf: instanceSideGroup) isBold
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testPrivateProtocolHasThePrivateIcon [

	self assert: (self definitionIconNameOf: (self groupNamed: 'private' of: ClyClassWithProtectedProtocolsMock)) equals: #protocolPrivate
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testProtocolHasNoIcon [
	| decoration |
	decoration := self decorationOf: (self groupNamed: 'accessing' of: ClyClassWithProtectedProtocolsMock).
	self deny: decoration hasDefinitionIcon.
	self assertEmpty: decoration extraIconNames
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testProtocolHasTheNormalColor [
	| accessingGroup |
	accessingGroup := self groupNamed: 'accessing' of: ClyClassWithProtectedProtocolsMock.
	self assert: (self colorMeaningOf: accessingGroup) equals: #normal
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testShouldBeImplementedIsAProblemOnTheInstanceSideOnly [
	| instanceSideMeaning classSideGroups |
	instanceSideMeaning := self colorMeaningOf: (self groupNamed: 'should be implemented' of: ClyClassWhichInheritsAbstractSubclassMock).
	classSideGroups := self groupsShownFor: ClyClassWhichInheritsAbstractSubclassMock class.
	self assert: instanceSideMeaning equals: #problem.
	self deny: (classSideGroups anySatisfy: [ :each | each name = 'should be implemented' ])
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUnclassifiedIsAProblem [
	| unclassifiedGroup |
	unclassifiedGroup := self groupNamed: Protocol unclassified of: ClyClass2FromP1Mock.
	self assert: (self colorMeaningOf: unclassifiedGroup) equals: #problem
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUndeclaredHasTheDebugIcon [

	self assert: (self definitionIconNameOf: (self groupNamed: 'undeclared' of: ClyClassWithUndeclares)) equals: #smallDebug
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUndeclaredIsAProblem [
	| undeclaredGroup |
	undeclaredGroup := self groupNamed: 'undeclared' of: ClyClassWithUndeclares.
	self assert: (self colorMeaningOf: undeclaredGroup) equals: #problem
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testVariableDefinitionIsSecondaryAndSmaller [
	| scope definitionGroup decoration |
	scope := ClyClassScope of: ClyClass2FromP1Mock in: ClyNavigationEnvironment currentImage.
	definitionGroup := ClyVarDefinitionMethodGroup
		withMethodsFrom: scope
		referencedAny: ClyInstanceVariable
		definedIn: ClyClass2FromP1Mock.
	decoration := self decorationOf: definitionGroup.
	self assert: decoration colorMeaning equals: #secondary.
	self assert: decoration isSmaller
]
