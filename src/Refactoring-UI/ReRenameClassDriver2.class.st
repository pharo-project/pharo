"
I coordinate the class rename workflow between the user interface and the rename refactoring. I am responsible for creating and configuring the refactoring with the new class name and selected scope, checking its applicability and behavior-preserving preconditions, and generating the changes used by the preview. I make the results of these checks available to the presenter so that the user can be informed about potential breaking changes.
"
Class {
	#name : 'ReRenameClassDriver2',
	#superclass : 'ReInteractionDriver',
	#instVars : [
		'oldName',
		'newName',
		'hasShadowing'
	],
	#category : 'Refactoring-UI-Drivers',
	#package : 'Refactoring-UI',
	#tag : 'Drivers'
}

{ #category : 'accessing' }
ReRenameClassDriver2 class >> driverName [

	^ 'Rename class'
]

{ #category : 'instance creation' }
ReRenameClassDriver2 class >> rename: oldName [
	
	^ self new 
		oldName: oldName;
		yourself
]

{ #category : 'initialization' }
ReRenameClassDriver2 >> applicabilityPreconditionsAreSatisfied [

	^ self checkApplicabilityPreconditions isNil
]

{ #category : 'actions' }
ReRenameClassDriver2 >> browseMethods [

	| references |
	references := hasShadowing violator .
	
	(Smalltalk tools toolNamed: #messageList)
		browse: (references collect: [ :ref | ref origin realClass lookupSelector: ref selector ])
		title: 'Methods containing references to a shared var that will shadow class reference after renaming' 
]

{ #category : 'actions' }
ReRenameClassDriver2 >> checkApplicabilityPreconditions [
	
	refactoring newName: newName. 
	
	^ refactoring failedApplicabilityMessage ifNil: [ self nameClashMessage ]
]

{ #category : 'actions' }
ReRenameClassDriver2 >> checkBehaviorPreconditions [

	| stream | 
	
	hasShadowing := self refactoring hasShadowingPrecondition .
	hasShadowing check ifTrue: [ ^ nil ].
	
	stream := String new writeStream.
	hasShadowing violationMessageOn: stream.
	^ stream contents
]

{ #category : 'actions' }
ReRenameClassDriver2 >> createAndSetNewRefactoring [

	super configureRefactoring .
	refactoring newName: newName
]

{ #category : 'initialization' }
ReRenameClassDriver2 >> initialize [

	super initialize
]

{ #category : 'configuration' }
ReRenameClassDriver2 >> instantiateRefactoring [

	^ ReRenameClassRefactoring model: self modelOnAllScopes rename: oldName
]

{ #category : 'accessing' }
ReRenameClassDriver2 >> model: aRBNamespace [
	"Pay attention when you specify a model that is a selection of the full environment. 
	Indeed imagine that you have a model of just one package, 
	the precondition may say that the new name is not the one of an already existing global 
	that is defined outside of your model (think of OrderedCollection) in this case
	when the refactoring will check then it will say that the name is ok, and you will destroy the system
	by creating a new class with the same name as an existing one."
	
	model := aRBNamespace
]

{ #category : 'private' }
ReRenameClassDriver2 >> nameClashMessage [
	"The refactoring only knows the names in its scopes, but the new name should be free in the whole system."

	| condition |
	condition := (RBCondition isGlobal: newName asSymbol in: RBNamespace new) not.
	^ condition check
		  ifTrue: [ nil ]
		  ifFalse: [ condition errorString ]
]

{ #category : 'accessing' }
ReRenameClassDriver2 >> newName [
	^ newName
]

{ #category : 'accessing' }
ReRenameClassDriver2 >> newName: aString [ 
	newName := aString
]

{ #category : 'accessing' }
ReRenameClassDriver2 >> oldName [
	^ oldName
]

{ #category : 'accessing' }
ReRenameClassDriver2 >> oldName: aString [ 
	oldName := aString
]

{ #category : 'actions' }
ReRenameClassDriver2 >> previewFor: aString [
	"Use a fresh driver so an obsolete preview cannot mutate the current model."

	| previewDriver result |
	previewDriver := self class new
		oldName: oldName;
		newName: aString;
		scopes: scopes;
		yourself.
	result := ReClassRenamePreview new driver: previewDriver; yourself.
	previewDriver createAndSetNewRefactoring.
	result errorMessage: previewDriver checkApplicabilityPreconditions.
	result errorMessage ifNil: [
		result warning: previewDriver checkBehaviorPreconditions.
		result compositeChange: previewDriver refactoring privateTransform ].
	^ result
]

{ #category : 'validation' }
ReRenameClassDriver2 >> previewPresenterClass [

	^ previewPresenterClass ifNil: [ previewPresenterClass := StRenameClassPreviewPresenter ]
]

{ #category : 'actions' }
ReRenameClassDriver2 >> renameClass [

	self applyChanges 
]

{ #category : 'accessing' }
ReRenameClassDriver2 >> runRefactoring [

	| presenter |
	
	super configureRefactoring .
	
	presenter := (self previewPresenterClass newApplication: self application)
		scopes: scopes;
		driver: self;
		name: oldName;
		openModal
]
