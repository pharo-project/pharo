Class {
	#name : 'ClyItemDecorationTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyItemDecorationTest >> cellOf: anObject decoratedBy: aDecorator [

	^ self cellOf: anObject decoratedByAll: { aDecorator }
]

{ #category : 'helpers' }
ClyItemDecorationTest >> cellOf: anObject decoratedByAll: decorators [
	"The browser runs the decorators of a row one after the other, on the same cell"

	| cell item |
	cell := ClyRecordingItemCellMorph new.
	item := ClyDataSourceItem new browserItem: (ClyBrowserItem named: anObject name with: anObject).
	decorators do: [ :each | each decorateMainTableCell: cell of: item ].
	^ cell
]

{ #category : 'helpers' }
ClyItemDecorationTest >> iconNamesOf: anObject decoratedBy: aDecorator [

	^ (self cellOf: anObject decoratedBy: aDecorator) allIconNames asArray
]

{ #category : 'helpers' }
ClyItemDecorationTest >> labelOf: anObject decoratedBy: aDecorator [

	^ (self cellOf: anObject decoratedBy: aDecorator) label
]

{ #category : 'helpers' }
ClyItemDecorationTest >> package [

	^ ClyClass1FromP1Mock package
]

{ #category : 'tests' }
ClyItemDecorationTest >> testAbstractClassIsItalicAndFaded [
	| cell plainColor |
	plainColor := ClyRecordingItemCellMorph new label color.
	cell := self cellOf: ClyClass1FromP1Mock decoratedBy: ClyAbstractClassTableDecorator.
	self assert: (cell label emphasis anyMask: TextEmphasis italic emphasisCode).
	self assert: cell label color equals: (cell fadedColorOf: plainColor)
]

{ #category : 'tests' }
ClyItemDecorationTest >> testAbstractClassKeepsTheStrikeOutOfDeprecation [
	| decorators cell |
	decorators := { ClyDeprecatedItemTableDecorator. ClyAbstractClassTableDecorator }.
	cell := self cellOf: ClyClass1FromP1Mock decoratedByAll: decorators.
	self assert: (cell label emphasis anyMask: TextEmphasis struckOut emphasisCode).
	self assert: (cell label emphasis anyMask: TextEmphasis italic emphasisCode)
]

{ #category : 'tests' }
ClyItemDecorationTest >> testClassCommentHasTheCommentsIcon [

	self assert: (self iconNamesOf: ClyClass1FromP1Mock decoratedBy: ClyClassCommentTableDecorator) equals: #( #comments )
]

{ #category : 'tests' }
ClyItemDecorationTest >> testClassHasItsSystemIcon [

	self assert: (self iconNamesOf: ClyClass1FromP1Mock decoratedBy: ClyClassIconTableDecorator) equals: { ClyClass1FromP1Mock systemIconName }
]

{ #category : 'tests' }
ClyItemDecorationTest >> testClassSideIsBold [
	| label |
	label := self labelOf: ClyClass1FromP1Mock decoratedBy: ClyClassSideBoldTableDecorator.
	self assert: (label emphasis anyMask: TextEmphasis bold emphasisCode)
]

{ #category : 'tests' }
ClyItemDecorationTest >> testDeprecatedIsStruckOut [
	| label |
	label := self labelOf: ClyClass1FromP1Mock decoratedBy: ClyDeprecatedItemTableDecorator.
	self assert: (label emphasis anyMask: TextEmphasis struckOut emphasisCode)
]

{ #category : 'tests' }
ClyItemDecorationTest >> testEmptyPackageHasTheEmptyPackageIcon [

	self assert: (self iconNamesOf: self package decoratedBy: ClyEmptyPackageTableDecorator) equals: #( #emptyPackage )
]

{ #category : 'tests' }
ClyItemDecorationTest >> testPackageHasThePackageIcon [

	self assert: (self iconNamesOf: self package decoratedBy: ClyPackageIconTableDecorator) equals: #( #package )
]

{ #category : 'tests' }
ClyItemDecorationTest >> testPackageOfAProjectUsesFullIndentation [
	| cell |
	cell := self cellOf: self package decoratedBy: ClyProjectTableIndentationDecorator.
	self assert: cell usesFullIndentation
]

{ #category : 'tests' }
ClyItemDecorationTest >> testProjectHasTheColoredPackageIcon [

	self assert: (self iconNamesOf: self package decoratedBy: ClyProjectIconTableDecorator) equals: #( #packageColored )
]

{ #category : 'tests' }
ClyItemDecorationTest >> testUncommentedClassHasTheUncommentedIcon [

	self assert: (self iconNamesOf: ClyClass1FromP1Mock decoratedBy: ClyUncommentedItemTableDecorator) equals: #( #uncommentedClass )
]
