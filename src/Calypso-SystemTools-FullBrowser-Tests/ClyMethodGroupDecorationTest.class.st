Class {
	#name : 'ClyMethodGroupDecorationTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> colorOfRowOf: aMethodGroup [
	"The method group pane decorates its rows this way"

	| cell |
	cell := ClyItemCellMorph new.
	ClyGroupItemTableDecorator
		decorateMainTableCell: cell
		of: (ClyDataSourceItem new browserItem: (ClyBrowserItem named: aMethodGroup name with: aMethodGroup)).
	^ cell label color
]

{ #category : 'helpers' }
ClyMethodGroupDecorationTest >> shouldBeImplementedGroupsOf: aClass [
	"Answer the ""should be implemented"" method group of aClass in an Array, or an empty Array when aClass has no inherited abstract method to implement."
	| scope |
	scope := ClyClassScope of: aClass in: ClyNavigationEnvironment currentImage.
	^ ClyRequiredMethodGroupProvider new buildGroupsFrom: scope
]

{ #category : 'tests' }
ClyMethodGroupDecorationTest >> testShouldBeImplementedIsRedOnTheInstanceSideOnly [
	| instanceSide classSide |
	instanceSide := self shouldBeImplementedGroupsOf: ClyClassWhichInheritsAbstractSubclassMock.
	classSide := self shouldBeImplementedGroupsOf: ClyClassWhichInheritsAbstractSubclassMock class.
	self assert: (self colorOfRowOf: instanceSide first) equals: Color red.
	self assertEmpty: classSide
]
