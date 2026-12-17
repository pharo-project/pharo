Class {
	#name : 'ClyItemDecorationTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyItemDecorationTest >> cellOf: anObject decoratedBy: aDecorator [
	"The browser decorates a row this way, once aDecorator wants to"

	| cell item |
	cell := ClyRecordingItemCellMorph new.
	item := ClyDataSourceItem new browserItem: (ClyBrowserItem named: anObject name with: anObject).
	aDecorator decorateMainTableCell: cell of: item.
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
ClyItemDecorationTest >> testAbstractClassIsItalicAndLighter [
	| plainColor label |
	plainColor := ClyRecordingItemCellMorph new label color.
	label := self labelOf: ClyClass1FromP1Mock decoratedBy: ClyAbstractClassTableDecorator.
	self assert: (label emphasis anyMask: TextEmphasis italic emphasisCode).
	self assert: label color equals: plainColor contrastingColorAdjustment contrastingColorAdjustment
]

{ #category : 'tests' }
ClyItemDecorationTest >> testClassCommentHasTheCommentsIcon [

	self assert: (self iconNamesOf: ClyClass1FromP1Mock decoratedBy: ClyClassCommentTableDecorator) equals: #( #comments )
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
