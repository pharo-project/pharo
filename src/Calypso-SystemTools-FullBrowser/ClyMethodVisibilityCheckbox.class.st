"
I am the checkbox that shows or hides the methods of a superclass in the method pane of the full browser, without drawing it. I am checked when my visibility level is active. Checking or unchecking me gives the browser the class scope of my level, toggled.

A row description holds me, and each UI draws me as its own checkbox.
"
Class {
	#name : 'ClyMethodVisibilityCheckbox',
	#superclass : 'Object',
	#instVars : [
		'browser',
		'visibilityLevel'
	],
	#category : 'Calypso-SystemTools-FullBrowser-UI',
	#package : 'Calypso-SystemTools-FullBrowser',
	#tag : 'UI'
}

{ #category : 'instance creation' }
ClyMethodVisibilityCheckbox class >> for: aBrowser level: aMethodVisibilityLevel [
	^self new
		browser: aBrowser;
		visibilityLevel: aMethodVisibilityLevel
]

{ #category : 'initialization' }
ClyMethodVisibilityCheckbox >> browser: anObject [
	browser := anObject
]

{ #category : 'controlling' }
ClyMethodVisibilityCheckbox >> checked: aBoolean [

	| newScope |
	self isChecked == aBoolean ifTrue: [ ^self ].

	newScope := visibilityLevel toggleScope.
	newScope isBasedOnEmptyBasis ifFalse: [
		browser restrictMethodVisibilityBy: newScope]
]

{ #category : 'testing' }
ClyMethodVisibilityCheckbox >> isChecked [

	^visibilityLevel isActive
]

{ #category : 'initialization' }
ClyMethodVisibilityCheckbox >> visibilityLevel: anObject [
	visibilityLevel := anObject
]
