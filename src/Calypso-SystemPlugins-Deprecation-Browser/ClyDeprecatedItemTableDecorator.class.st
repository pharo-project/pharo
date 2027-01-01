"
I decorate deprecated methods in the table with struck out font
"
Class {
	#name : 'ClyDeprecatedItemTableDecorator',
	#superclass : 'ClyTableDecorator',
	#category : 'Calypso-SystemPlugins-Deprecation-Browser',
	#package : 'Calypso-SystemPlugins-Deprecation-Browser'
}

{ #category : 'decoration' }
ClyDeprecatedItemTableDecorator class >> decorateTableCell: anItemCellMorph of: aDataSourceItem [

	anItemCellMorph beStruckOut
]

{ #category : 'decoration' }
ClyDeprecatedItemTableDecorator class >> wantsDecorateTableCellOf: aDataSourceItem [
	^aDataSourceItem isMarkedWith: ClyDeprecatedItemTag
]
