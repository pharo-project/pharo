Class {
	#name : 'ClyMethodGroupDecorationTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> colorOfRowOf: aMethodGroup [

	^ (self decoratedCellOf: aMethodGroup) label color
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> decoratedCellOf: aMethodGroup [
	"The method group pane decorates its rows this way"

	| cell |
	cell := ClyRecordingItemCellMorph new.
	ClyGroupItemTableDecorator
		decorateMainTableCell: cell
		of: (ClyDataSourceItem new browserItem: (ClyBrowserItem named: aMethodGroup name with: aMethodGroup)).
	^ cell
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> groupNamed: aString of: aClass [

	^ (self groupsShownFor: aClass) detect: [ :each | each name = aString ]
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> groupsShownFor: aClass [
	"Answer the method groups the browser shows for aClass. Some providers always build their group, and the class scope keeps it only when a method of aClass belongs to it"
	| scope groups |
	scope := ClyClassScope of: aClass in: ClyNavigationEnvironment currentImage.
	groups := OrderedCollection new.
	scope methodGroupsDo: [ :each | groups add: each ].
	^ groups
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> iconNamesOfRowOf: aMethodGroup [

	^ (self decoratedCellOf: aMethodGroup) allIconNames
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testDeprecatedIsStruckOut [
	| label |
	label := (self decoratedCellOf: (self groupNamed: 'deprecated' of: ClyClassWithDeprecatedMethods)) label.
	self assert: (label emphasis anyMask: TextEmphasis struckOut emphasisCode)
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testExtensionsHaveTheExtensionIcon [

	self
		assert: (self iconNamesOfRowOf: (self groupNamed: 'extensions' of: ClySubclassLOfClass0FromPExtendedByP1Mock)) asArray
		equals: #( #protocolExtension )
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testFFIHasItsIcon [

	self
		assert: (self iconNamesOfRowOf: (self groupNamed: 'ffi calls' of: ClyClassWithFFIMethods)) asArray
		equals: #( #recoverLostChanges )
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testFlagsHaveTheFlagIcon [

	self
		assert: (self iconNamesOfRowOf: (self groupNamed: 'flags' of: ClyClassWithFlags)) asArray
		equals: #( #flag )
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testGroupThatCannotBeEditedHasTheFrozenColor [
	| cell |
	cell := self decoratedCellOf: (self groupNamed: 'ffi calls' of: ClyClassWithFFIMethods).
	self assert: cell label color equals: cell theme calypsoFrozenItemColor
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testInitializationProtocolHasTheProtectedIcon [

	self
		assert: (self iconNamesOfRowOf: (self groupNamed: 'initialization' of: ClyClassWithProtectedProtocolsMock)) asArray
		equals: #( #protocolProtected )
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testPrivateProtocolHasThePrivateIcon [

	self
		assert: (self iconNamesOfRowOf: (self groupNamed: 'private' of: ClyClassWithProtectedProtocolsMock)) asArray
		equals: #( #protocolPrivate )
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testProtocolHasNoIcon [

	self assertEmpty: (self iconNamesOfRowOf: (self groupNamed: 'accessing' of: ClyClassWithProtectedProtocolsMock))
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testProtocolHasNotTheFrozenColor [
	| cell |
	cell := self decoratedCellOf: (self groupNamed: 'accessing' of: ClyClassWithProtectedProtocolsMock).
	self deny: cell label color equals: cell theme calypsoFrozenItemColor
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testShouldBeImplementedIsRedOnTheInstanceSideOnly [
	| classSideGroups |
	classSideGroups := self groupsShownFor: ClyClassWhichInheritsAbstractSubclassMock class.
	self
		assert: (self colorOfRowOf: (self groupNamed: 'should be implemented' of: ClyClassWhichInheritsAbstractSubclassMock))
		equals: Color red.
	self deny: (classSideGroups anySatisfy: [ :each | each name = 'should be implemented' ])
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUnclassifiedIsRed [

	self assert: (self colorOfRowOf: (self groupNamed: Protocol unclassified of: ClyClass2FromP1Mock)) equals: Color red
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUndeclaredHasTheDebugIcon [

	self
		assert: (self iconNamesOfRowOf: (self groupNamed: 'undeclared' of: ClyClassWithUndeclares)) asArray
		equals: #( #smallDebug )
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUndeclaredIsRed [

	self assert: (self colorOfRowOf: (self groupNamed: 'undeclared' of: ClyClassWithUndeclares)) equals: Color red
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testVariableDefinitionIsGrayAndOnePointSmaller [
	| scope definitionGroup label |
	scope := ClyClassScope of: ClyClass2FromP1Mock in: ClyNavigationEnvironment currentImage.
	definitionGroup := ClyVarDefinitionMethodGroup
		withMethodsFrom: scope
		referencedAny: ClyInstanceVariable
		definedIn: ClyClass2FromP1Mock.
	label := (self decoratedCellOf: definitionGroup) label.
	self assert: label color equals: Color gray.
	self assert: label font pointSize equals: StringMorph new font pointSize - 1
]
