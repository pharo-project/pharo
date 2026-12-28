Class {
	#name : 'SystemNavigationBrowseClassesTest',
	#superclass : 'TestCase',
	#instVars : [
		'navigation',
		'shownClasses',
		'shownTitle'
	],
	#category : 'Tools-Tests-Base',
	#package : 'Tools-Tests',
	#tag : 'Base'
}

{ #category : 'running' }
SystemNavigationBrowseClassesTest >> setUp [

	| classList tools |
	super setUp.
	classList := MockObject new.
	classList
		on: #browseClasses:title:
		withArguments: { MockObject any. MockObject any }
		verify: [ :classes :aString |
			shownClasses := classes.
			shownTitle := aString ].
	tools := ToolRegistry new.
	tools register: classList as: #classList.
	navigation := SystemNavigationStub new tools: tools
]

{ #category : 'tests' }
SystemNavigationBrowseClassesTest >> testBrowseAllUsersOfTraitShowsTheUsersOfTheTrait [

	navigation browseAllUsersOfTrait: TEquality.

	self assertCollection: shownClasses hasSameElements: TEquality traitUsers.
	self assert: shownTitle equals: 'Users of TEquality'
]

{ #category : 'tests' }
SystemNavigationBrowseClassesTest >> testBrowseClassCommentsWithStringShowsTheClassesWithTheMatchingComments [

	navigation browseClassCommentsWithString: 'i am a systemnavigation for the tests' matchCase: false.

	self assertCollection: shownClasses hasSameElements: { SystemNavigationStub }.
	self assert: shownTitle equals: 'Class comments containing ''i am a systemnavigation for the tests'' (case-insensitive)'
]

{ #category : 'tests' }
SystemNavigationBrowseClassesTest >> testBrowseClassesWithNamesContainingShowsTheMatchingClasses [

	navigation browseClassesWithNamesContaining: 'NavigationBrowseClassesT' caseSensitive: true.

	self assertCollection: shownClasses hasSameElements: { self class }.
	self assert: shownTitle equals: 'Class names containing NavigationBrowseClassesT'
]
