"
I am a tool that previews refactoring changes to the user. User can change the scope of the refactoring (default scopes are: class, hierarchy, package and image) and manually pick which changes to apply and which ones to skip. I am usually opened by `RBDriver` subclasses.

I am responsible for keeping track of `selectedChanges` (which changes to apply). When user selects a change from the list of all changes, I display a diff between old and new version of that change. When user accepts changes he wants to execute, I am responsible for invoking `RBRefactoryChangeManager` to perform them.

"
Class {
	#name : 'StRefactoringPreviewPresenter',
	#superclass : 'SpPresenter',
	#instVars : [
		'changes',
		'changesInScope',
		'selectedChanges',
		'scopes',
		'activeScope',
		'table',
		'diffPresenter',
		'scopeLabel',
		'scopeDropList',
		'buttonOk',
		'buttonCancel',
		'compositeChange',
		'refactoring',
		'selectionCheckBox'
	],
	#category : 'Refactoring-UI-UI',
	#package : 'Refactoring-UI',
	#tag : 'UI'
}

{ #category : 'instance creation' }
StRefactoringPreviewPresenter class >> withChanges: changes scopes: scopes [
	
	^ self new
		  changesFrom: changes scopes: scopes;
		  yourself
]

{ #category : 'action' }
StRefactoringPreviewPresenter >> accept [

	(self okToChange not or: [ selectedChanges isEmptyOrNil ]) ifTrue: [
		self closeWindow.
		self application inform: 'No changes to apply.'.
		^ self ].
	self performChanges.
	self updateGlobalActiveScope.
	self closeWindow
]

{ #category : 'private' }
StRefactoringPreviewPresenter >> buildDiffFor: aChange [

	^ diffPresenter
		  leftText: aChange oldVersionTextToDisplay;
		  rightText: aChange textToDisplay
]

{ #category : 'initialization' }
StRefactoringPreviewPresenter >> changesFrom: aCompositeChange [

	compositeChange := aCompositeChange.
	"we keep the composite because we want to use it for performing changes later on."
	
	changes := aCompositeChange changesToDisplayIn: self.
	self updateScopeList.
	self updateChanges.
	self updateTablePresenter
]

{ #category : 'initialization' }
StRefactoringPreviewPresenter >> changesFrom: aCompositeChange scopes: aCollection [

	scopes := aCollection.
	self changesFrom: aCompositeChange.
]

{ #category : 'private' }
StRefactoringPreviewPresenter >> childrenForChange: aChange [

    ^ aChange dependentChanges
]

{ #category : 'action' }
StRefactoringPreviewPresenter >> closeWindow [

	self withWindowDo: [ :window | window close ]
]

{ #category : 'initialization' }
StRefactoringPreviewPresenter >> connectPresenters [

    table whenSelectionChangedDo: [ :selection |
        | change |
        change := selection selectedItem.
        self updateSelectionControlFor: change.
        change ifNotNil: [
            self buildDiffFor: change ] ].

    selectionCheckBox whenActivatedDo: [
        table selection selectedItem ifNotNil: [ :change |
            self selectChange: change ] ].

    selectionCheckBox whenDeactivatedDo: [
        table selection selectedItem ifNotNil: [ :change |
            self deselectChange: change ] ].

    scopeDropList whenSelectedItemChangedDo: [ :scope |
        self
            updateActiveScope;
            updateChanges;
            updateTablePresenter ].

    buttonCancel action: [ self closeWindow ].
    buttonOk action: [ self accept ]
]

{ #category : 'api - focus' }
StRefactoringPreviewPresenter >> defaultKeyboardFocus [

	^ buttonOk
]

{ #category : 'layout' }
StRefactoringPreviewPresenter >> defaultLayout [

    | scopesLayout |

    scopesLayout := SpBoxLayout newLeftToRight
        vAlignCenter;
        spacing: 5;
        add: scopeLabel expand: false;
        add: scopeDropList;
        yourself.

    ^ SpBoxLayout newTopToBottom
        spacing: 5;
        add: scopesLayout expand: false;
        add: table;
        add: selectionCheckBox expand: false;
        add: diffPresenter;
        yourself
]

{ #category : 'private' }
StRefactoringPreviewPresenter >> deselectChange: aChange [

    (self isSelectableChange: aChange)
        ifFalse: [ ^ self ].

    selectedChanges remove: aChange ifAbsent: [ ^ self ].
    table refresh
]

{ #category : 'accessing' }
StRefactoringPreviewPresenter >> globalActiveScope [

	^ ScopesManager activeScope
]

{ #category : 'initialization' }
StRefactoringPreviewPresenter >> initializeDialogWindow: aDialogWindowPresenter [
	"Used to initialize the model in the case of the use into a dialog window.
	 Override this to set buttons other than the default (Ok, Cancel)."
	
	aDialogWindowPresenter
		addButton: 'Cancel' do: [ :presenter | presenter close ];
		addDefaultButton: 'Ok' do: [ :presenter | 
			self accept.
			presenter close ]
]

{ #category : 'initialization' }
StRefactoringPreviewPresenter >> initializePresenters [

    diffPresenter := self newDiff.

    table := self newTreeTable
        hideColumnHeaders;
        children: [ :change | self childrenForChange: change ];
        addColumn: (SpStringTableColumn evaluated: #name);
        addColumn: (SpStringTableColumn evaluated:
            [ :change | self selectionStatusFor: change ]);
        yourself.

    selectionCheckBox := self newCheckBox
        label: 'Include selected change';
        enabled: false;
        yourself.

    scopeLabel := self newLabel label: 'Scope '.
    scopeDropList := self newDropList.
    scopeDropList display: [ :scope | scope description ].

    buttonOk := self newButton
        label: 'Ok';
        icon: (self iconNamed: #smallOk).

    buttonCancel := self newButton
        label: 'Cancel';
        icon: (self iconNamed: #smallCancel)
]

{ #category : 'testing' }
StRefactoringPreviewPresenter >> isChangeSelected: aChange [

    ^ selectedChanges includes: aChange
]

{ #category : 'testing' }
StRefactoringPreviewPresenter >> isSelectableChange: aChange [

    ^ changesInScope anySatisfy: [ :each |
        each == aChange ]
]

{ #category : 'action' }
StRefactoringPreviewPresenter >> performChanges [
	"the following behavior should not be kept in the UI. 
	It should be moved to the driver or the refactoring itself because the driver is a model of interaction.
	May be this should be in the refactoring."

	[ ReChangeManager instance
			performChanges: selectedChanges ]
		asJob
		title: 'Refactoring';
		run
]

{ #category : 'accessing' }
StRefactoringPreviewPresenter >> refactoring: aRBRemoveMethodDriver [ 
	refactoring := aRBRemoveMethodDriver
]

{ #category : 'private' }
StRefactoringPreviewPresenter >> selectChange: aChange [

    (self isSelectableChange: aChange) ifTrue: [
        (selectedChanges includes: aChange) ifFalse: [
            selectedChanges add: aChange.
            table refresh ] ]
]

{ #category : 'private' }
StRefactoringPreviewPresenter >> selectionStatusFor: aChange [

    (self isSelectableChange: aChange)
        ifFalse: [ ^ 'Dependent' ].

    ^ (self isChangeSelected: aChange)
        ifTrue: [ 'Included' ]
        ifFalse: [ 'Excluded' ]
]

{ #category : 'update' }
StRefactoringPreviewPresenter >> updateActiveScope [

	activeScope := scopeDropList selectedItem asRBEnvironment
]

{ #category : 'update' }
StRefactoringPreviewPresenter >> updateChanges [

	changesInScope := changes select: [ :change |
							change isInScope: activeScope ].
						
	selectedChanges := OrderedCollection withAll: changesInScope
]

{ #category : 'update' }
StRefactoringPreviewPresenter >> updateGlobalActiveScope [

	ScopesManager activeScope: scopeDropList selectedItem asRBEnvironment
]

{ #category : 'update' }
StRefactoringPreviewPresenter >> updateScopeList [

	scopeDropList items: scopes.
	self globalActiveScope 
		ifNotNil: [ :scope | scopeDropList selectItem: scope ]
		ifNil: [ scopeDropList selectFirst ]
]

{ #category : 'private' }
StRefactoringPreviewPresenter >> updateSelectionControlFor: aChange [

    selectionCheckBox enabled: false.

    aChange ifNil: [
        selectionCheckBox state: false.
        ^ self ].

    selectionCheckBox state: (self isChangeSelected: aChange).
    selectionCheckBox enabled: (self isSelectableChange: aChange)
]

{ #category : 'update' }
StRefactoringPreviewPresenter >> updateTablePresenter [

    table roots: changesInScope.
    table expandAll.
    changesInScope ifNotEmpty: [
        table selectItem: changesInScope first ]
]

{ #category : 'accessing' }
StRefactoringPreviewPresenter >> windowTitle [ 
	
	^ 'Refactoring changes'
]
