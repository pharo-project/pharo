Class {
	#name : 'ClyRowDecorationTest',
	#superclass : 'TestCase',
	#instVars : [
		'decoration'
	],
	#category : 'Calypso-NavigationModel-Tests',
	#package : 'Calypso-NavigationModel-Tests'
}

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
	self assertEmpty: decoration extraIconNames.
	self deny: decoration isBold.
	self deny: decoration isStruckOut.
	self deny: decoration isSmaller.
	self assert: decoration colorMeaning equals: #normal
]

{ #category : 'tests' }
ClyRowDecorationTest >> testStylesAddUp [

	decoration beBold.
	decoration beStruckOut.
	decoration beSmaller.
	self assert: decoration isBold.
	self assert: decoration isStruckOut.
	self assert: decoration isSmaller
]

{ #category : 'tests' }
ClyRowDecorationTest >> testUnknownColorMeaningFails [

	self should: [ decoration colorMeaning: #problme ] raise: NotFound
]
