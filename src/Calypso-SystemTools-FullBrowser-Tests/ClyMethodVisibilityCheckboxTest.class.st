"
I play the browser: the checkbox gives me the scope it restricts the methods to.
"
Class {
	#name : 'ClyMethodVisibilityCheckboxTest',
	#superclass : 'TestCase',
	#instVars : [
		'restrictedScopes'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClyMethodVisibilityCheckboxTest >> checkboxShowing: aSuperclass in: aClassScope [

	^ ClyMethodVisibilityCheckbox
		for: self
		level: (ClySuperclassVisibilityLevel of: aClassScope toShow: aSuperclass)
]

{ #category : 'browser' }
ClyMethodVisibilityCheckboxTest >> restrictMethodVisibilityBy: aClassScope [

	restrictedScopes add: aClassScope
]

{ #category : 'helpers' }
ClyMethodVisibilityCheckboxTest >> scopeOf: classes [

	^ ClyClassScope ofAll: classes in: ClyNavigationEnvironment currentImage
]

{ #category : 'running' }
ClyMethodVisibilityCheckboxTest >> setUp [

	super setUp.
	restrictedScopes := OrderedCollection new
]

{ #category : 'tests' }
ClyMethodVisibilityCheckboxTest >> testCheckingShowsTheSuperclass [
	| checkbox |
	checkbox := self checkboxShowing: ClyClass1FromP1Mock in: (self scopeOf: { ClyClass2FromP1Mock }).
	checkbox checked: true.
	self assert: restrictedScopes size equals: 1.
	self assert: (restrictedScopes first includesClass: ClyClass1FromP1Mock)
]

{ #category : 'tests' }
ClyMethodVisibilityCheckboxTest >> testCheckingWhenCheckedDoesNothing [
	| checkbox |
	checkbox := self checkboxShowing: ClyClass1FromP1Mock in: (self scopeOf: { ClyClass2FromP1Mock. ClyClass1FromP1Mock }).
	checkbox checked: true.
	self assertEmpty: restrictedScopes
]

{ #category : 'tests' }
ClyMethodVisibilityCheckboxTest >> testIsCheckedWhenTheSuperclassIsShown [
	| checkbox |
	checkbox := self checkboxShowing: ClyClass1FromP1Mock in: (self scopeOf: { ClyClass2FromP1Mock. ClyClass1FromP1Mock }).
	self assert: checkbox isChecked
]

{ #category : 'tests' }
ClyMethodVisibilityCheckboxTest >> testIsNotCheckedWhenTheSuperclassIsHidden [
	| checkbox |
	checkbox := self checkboxShowing: ClyClass1FromP1Mock in: (self scopeOf: { ClyClass2FromP1Mock }).
	self deny: checkbox isChecked
]

{ #category : 'tests' }
ClyMethodVisibilityCheckboxTest >> testUncheckingHidesTheSuperclass [
	| checkbox |
	checkbox := self checkboxShowing: ClyClass1FromP1Mock in: (self scopeOf: { ClyClass2FromP1Mock. ClyClass1FromP1Mock }).
	checkbox checked: false.
	self assert: restrictedScopes size equals: 1.
	self deny: (restrictedScopes first includesClass: ClyClass1FromP1Mock)
]
