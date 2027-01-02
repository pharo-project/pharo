"
I am a command to find class and show it in the browser.

By default I am executed by cmd+f shortcut
"
Class {
	#name : 'ClyFindClassCommand',
	#superclass : 'ClyBrowserCommand',
	#instVars : [
		'class'
	],
	#category : 'Calypso-SystemTools-Core-Commands-Classes',
	#package : 'Calypso-SystemTools-Core',
	#tag : 'Commands-Classes'
}

{ #category : 'execution' }
ClyFindClassCommand >> classQuery [

	| packages sortedClasses |
	sortedClasses := ClyAllClassesQuery sorted.
	packages := self context selectedPackages.
	packages ifEmpty: [ ^ sortedClasses ].
	^ ClyQuery
		  unionFrom: (Package prepareClassQueriesFrom: packages in: self browser navigationEnvironment)
		  as: sortedClasses requiredResult
]

{ #category : 'execution' }
ClyFindClassCommand >> executeRefactoring [

	self browser selectClass: class
]

{ #category : 'accessing' }
ClyFindClassCommand >> iconName [
	^#smallFind
]

{ #category : 'testing' }
ClyFindClassCommand >> isAvailableInMenuOf: aToolContext [

	^ aToolContext isFullBrowserPackageContext
]

{ #category : 'accessing' }
ClyFindClassCommand >> name [
	^'Find class'
]

{ #category : 'execution' }
ClyFindClassCommand >> prepareFullExecution [

	super prepareFullExecution.
	class := self context requestSingleClass: 'Choose class' fromQuery: self classQuery
]
