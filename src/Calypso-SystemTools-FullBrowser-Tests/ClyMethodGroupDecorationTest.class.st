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
	cell := ClyMainItemCellMorph new.
	ClyGroupItemTableDecorator
		decorateMainTableCell: cell
		of: (ClyDataSourceItem new browserItem: (ClyBrowserItem named: aMethodGroup name with: aMethodGroup)).
	^ cell
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> groupsOf: aClass builtBy: aProviderClass [
	"Answer the method groups aProviderClass builds for aClass, as the browser does: none when aClass has no method for them"
	| scope |
	scope := ClyClassScope of: aClass in: ClyNavigationEnvironment currentImage.
	^ aProviderClass new buildGroupsFrom: scope
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> shouldBeImplementedGroupsOf: aClass [
	"Answer the ""should be implemented"" method group of aClass in an Array, or an empty Array when aClass has no inherited abstract method to implement."
	^ self groupsOf: aClass builtBy: ClyRequiredMethodGroupProvider
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testDeprecatedIsStruckOut [
	| deprecatedGroups label |
	deprecatedGroups := self groupsOf: ClyClassWithDeprecatedMethods builtBy: ClyDeprecatedMethodGroupProvider.
	label := (self decoratedCellOf: deprecatedGroups first) label.
	self assert: (label emphasis anyMask: TextEmphasis struckOut emphasisCode)
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testGroupThatCannotBeEditedIsGray [
	| ffiGroups |
	ffiGroups := self groupsOf: ClyClassWithFFIMethods builtBy: ClyFFIMethodGroupProvider.
	self assert: (self colorOfRowOf: ffiGroups first) equals: Smalltalk ui theme calypsoFrozenItemColor
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testProtocolIsNotGray [
	| protocolGroups |
	protocolGroups := self groupsOf: ClyClass1FromP1Mock builtBy: ClyMethodsInProtocolGroupProvider.
	self deny: (self colorOfRowOf: protocolGroups first) equals: Smalltalk ui theme calypsoFrozenItemColor
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testShouldBeImplementedIsRedOnTheInstanceSideOnly [
	| instanceSide classSide |
	instanceSide := self shouldBeImplementedGroupsOf: ClyClassWhichInheritsAbstractSubclassMock.
	classSide := self shouldBeImplementedGroupsOf: ClyClassWhichInheritsAbstractSubclassMock class.
	self assert: (self colorOfRowOf: instanceSide first) equals: Color red.
	self assertEmpty: classSide
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUnclassifiedIsRed [
	| unclassifiedGroups |
	unclassifiedGroups := self groupsOf: ClySubclassN1OfClass1FromP1Mock builtBy: ClyUnclassifiedMethodGroupProvider.
	self assert: (self colorOfRowOf: unclassifiedGroups first) equals: Color red
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testUndeclaredIsRed [
	| undeclaredGroups |
	undeclaredGroups := self groupsOf: ClyClassWithUndeclares builtBy: ClyUndeclaredMethodGroupProvider.
	self assert: (self colorOfRowOf: undeclaredGroups first) equals: Color red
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
