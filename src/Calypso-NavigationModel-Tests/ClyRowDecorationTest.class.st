Class {
	#name : 'ClyRowDecorationTest',
	#superclass : 'TestCase',
	#instVars : [
		'decoration'
	],
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

{ #category : 'checkbox' }
ClyRowDecorationTest >> checked: aBoolean [
]

{ #category : 'checkbox' }
ClyRowDecorationTest >> isChecked [

	^ false
]

{ #category : 'running' }
ClyRowDecorationTest >> setUp [

	super setUp.
	decoration := ClyRowDecoration new
]

{ #category : 'tests' }
ClyRowDecorationTest >> testExtraIconsAreAllKeptInOrder [

	decoration addExtraIcon: #hierarchy.
	decoration addExtraIcon: #trait.
	self assert: decoration extraIconNames asArray equals: #( #hierarchy #trait )
]

{ #category : 'tests' }
ClyRowDecorationTest >> testKeepsTheDefinitionCheckbox [

	decoration definitionCheckbox: self.
	self assert: decoration hasDefinitionCheckbox.
	self assert: decoration definitionCheckbox identicalTo: self
]

{ #category : 'tests' }
ClyRowDecorationTest >> testKeepsTheExtraCheckboxes [

	decoration addExtraCheckbox: self.
	self assert: decoration extraCheckboxes asArray equals: { self }
]

{ #category : 'tests' }
ClyRowDecorationTest >> testKeepsTheFullIndentation [

	decoration useFullIndentation.
	self assert: decoration usesFullIndentation
]

{ #category : 'tests' }
ClyRowDecorationTest >> testLastColorMeaningWins [

	decoration colorMeaning: #computed.
	decoration colorMeaning: #problem.
	self assert: decoration colorMeaning equals: #problem
]

{ #category : 'tests' }
ClyRowDecorationTest >> testLastDefinitionIconWins [

	decoration definitionIcon: #flag.
	decoration definitionIcon: #smallDebug.
	self assert: decoration hasDefinitionIcon.
	self assert: decoration definitionIconName equals: #smallDebug
]

{ #category : 'tests' }
ClyRowDecorationTest >> testNewDecorationIsPlain [

	self deny: decoration hasDefinitionIcon.
	self deny: decoration hasDefinitionCheckbox.
	self assertEmpty: decoration extraIconNames.
	self assertEmpty: decoration extraCheckboxes.
	self deny: decoration isBold.
	self deny: decoration isItalic.
	self deny: decoration isStruckOut.
	self deny: decoration isLighter.
	self deny: decoration isSmaller.
	self deny: decoration usesFullIndentation.
	self assert: decoration colorMeaning equals: #normal
]

{ #category : 'tests' }
ClyRowDecorationTest >> testStylesAddUp [

	decoration beBold.
	decoration beItalic.
	decoration beStruckOut.
	decoration beLighter.
	decoration beSmaller.
	self assert: decoration isBold.
	self assert: decoration isItalic.
	self assert: decoration isStruckOut.
	self assert: decoration isLighter.
	self assert: decoration isSmaller
]

{ #category : 'tests' }
ClyRowDecorationTest >> testUnknownColorMeaningFails [

	self should: [ decoration colorMeaning: #problme ] raise: NotFound
]
