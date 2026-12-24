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
		'refactoring'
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

{ #category : 'actions' }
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

{ #category : 'actions' }
StRefactoringPreviewPresenter >> closeWindow [

	self withWindowDo: [ :window | window close ]
]

{ #category : 'initialization' }
StRefactoringPreviewPresenter >> connectPresenters [

    table whenSelectionChangedDo: [ :selection |
        selection selectedItem ifNotNil: [
            self buildDiffFor: selection selectedItem ] ].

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
        addColumn: (SpCompositeTableColumn new
            addColumn: ((SpCheckBoxTableColumn
                evaluated: [ :change | self isChangeChecked: change ])
                onActivation: [ :change |
                    self toggleChange: change included: true ];
                onDeactivation: [ :change |
                    self toggleChange: change included: false ];
                beNotExpandable);
            addColumn: (SpStringTableColumn evaluated: #name);
            yourself);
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
StRefactoringPreviewPresenter >> isChangeChecked: aChange [

    (self isSelectableChange: aChange)
        ifTrue: [ ^ self isChangeSelected: aChange ].

    ^ selectedChanges anySatisfy: [ :parent |
        (self childrenForChange: parent)
            anySatisfy: [ :child | child == aChange ] ]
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

{ #category : 'actions' }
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
StRefactoringPreviewPresenter >> toggleChange: aChange included: aBoolean [

    (self isSelectableChange: aChange)
        ifFalse: [
            table refresh.
            ^ self ].

    aBoolean
        ifTrue: [ self selectChange: aChange ]
        ifFalse: [ self deselectChange: aChange ]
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
	"With only one scope the user did not choose it, so I keep the active one."

	scopes size > 1 ifFalse: [ ^ self ].
	ScopesManager activeScope: scopeDropList selectedItem asRBEnvironment
]

{ #category : 'update' }
StRefactoringPreviewPresenter >> updateScopeList [

	scopeDropList items: scopes.
	(scopes includes: self globalActiveScope)
		ifTrue: [ scopeDropList selectItem: self globalActiveScope ]
		ifFalse: [ scopeDropList selectFirst ]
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
