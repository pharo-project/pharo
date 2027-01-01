"
Provides a presenter for editing a method name. The editor also handles arguments and currently can:

- Add an argument by clicking in `+` button. 
- Remove an argument (currently selecting the argument, right-click to bring a contextual menu and then choose `Remove` option).
- Re-order arguments by clicking on each argument and using up and down arrows.
"
Class {
	#name : 'StMethodNameEditorPresenter',
	#superclass : 'SpPresenter',
	#instVars : [
		'selectorInput',
		'argumentsList',
		'previewResult',
		'upButton',
		'downButton',
		'addButton',
		'methodName',
		'args',
		'invalidArgNames',
		'canAddArgs',
		'canEditName',
		'requestor'
	],
	#category : 'Refactoring-UI-UI',
	#package : 'Refactoring-UI',
	#tag : 'UI'
}

{ #category : 'actions' }
StMethodNameEditorPresenter >> addArgumentToKeywordSelector: anArgument [
	"The argument is an instance of RBArgumentName"
	| newKeyword newArgName insertIndex newArg |

	newKeyword := self cleanedKeywordPart.
	newArgName := self newArgName: (self getNewArgumentName ifNil: [ '' ]).
	insertIndex := self insertionIndexAfter: anArgument.
	self selectorInput text: (self selectorTextWithKeywordPart: newKeyword , ':' insertedBefore: insertIndex).
	newArg := RBArgumentName name: newArgName value: 'nil'.
	argumentsList items: (argumentsList items copyUpThrough: anArgument)
		, { newArg }
		, (argumentsList items copyAfter: anArgument).
	argumentsList selectIndex: insertIndex.
	self canEditName: true.
	self updateLabel
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> addArgumentToUnarySelector [
	| newArgName newArg |

	newArgName := self newArgName: (self getNewArgumentName ifNil: [ '' ]).
	newArg := RBArgumentName name: newArgName value: 'nil'.
	argumentsList items: { newArg }.
	self selectorInput text: self selectorInput text , ':'.
	argumentsList selectIndex: 1.
	self canEditName: true.
	self updateLabel
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> addButton [
	^ addButton
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> argumentsList [
	^ argumentsList
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> argumentsListActions [

	^ SpActionGroup new
		addActionWith: [ :anItem | anItem
			name: 'Rename';
			actionEnabled: [ argumentsList selectedItem canBeRenamed ];
			iconName: #edit;
			action: [ self renameArgument: argumentsList selectedItem ] ];
		addActionWith: [ :anItem | anItem
			name: 'Add';
			actionEnabled: [ self canAddArgs ];
			iconName: #add;
			action: [ self addArgumentToKeywordSelector: argumentsList selectedItem ] ];
		addActionWith: [ :anItem | anItem
			name: 'Remove';
			actionEnabled: [ argumentsList selectedItem canBeRemoved ];
			shortcutKey: $x actionModifier;
			iconName: #remove;
			description: 'Remove argument';
			action: [ self removeArgument: argumentsList selectedItem ] ];
		yourself
]

{ #category : 'testing' }
StMethodNameEditorPresenter >> canAddArgs [
	^ canAddArgs ifNil: [ canAddArgs := false ]
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> canAddArgs: aBoolean [
	canAddArgs := aBoolean.
	addButton enabled: canAddArgs
]

{ #category : 'testing' }
StMethodNameEditorPresenter >> canEditName [
	^ canEditName ifNil: [ canEditName := true ]
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> canEditName: aBoolean [
	canEditName := aBoolean.
	selectorInput enabled: canEditName
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> canRemoveArgs: anObject [

	argumentsList items do: [ :arg | arg canBeRemoved: anObject ]
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> canRenameArgs: anObject [

	argumentsList items do: [ :arg | arg canBeRenamed: anObject ]
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> cancelled [
	
	^ self withWindowDo: #cancelled
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> cleanedKeywordPart [
	"Answer the keyword part entered by the user, sanitized. 'with' is used
	when nothing usable was entered."
	| keyword |

	keyword := self getNewKeywordPartBodyName ifNil: [ '' ].
	keyword := (keyword select: [ :each | each isAlphaNumeric ]) asString.
	^ keyword ifEmpty: [ 'with' ]
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> computePermutation [

	| index |
	index := 0.
	^ argumentsList items collect: [ :e |
		args indexOf: e name ifAbsent: [ index := index -1. index ] ]
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> connectPresenters [

	selectorInput
		addShortcutWith: [ :action | action 
			shortcutKey: Character cr asKeyCombination;
			action: [ self renameMethodAndClose: self owner ] ];
		addShortcutWith: [ :action | action 
			shortcutKey: Character escape asKeyCombination;
			action: [ self owner triggerCancelAction; close ] ]
]

{ #category : 'layout' }
StMethodNameEditorPresenter >> defaultLayout [

	| argumentsEditor |

	argumentsEditor := SpBoxLayout newLeftToRight
		add: argumentsList;
		add: (SpBoxLayout newTopToBottom
				add: upButton expand: false;
				add: downButton expand: false;
				add: addButton expand: false;
				yourself)
			expand: false;
		yourself.

	^ SpGridLayout new
		borderWidth: 5;
		beColumnNotHomogeneous;
		column: 2 expand: true;
		build: [ :builder | builder
			add: 'Selector'; add: selectorInput; nextRow;
			add: 'Arguments'; add: argumentsEditor; nextRow;
			add: 'Preview'; add: previewResult; nextRow ];
		yourself
]

{ #category : 'accessing - ui' }
StMethodNameEditorPresenter >> downButton [
	^ downButton
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> getNewArgumentName [
	^ self request: 'Enter argument name' initialAnswer: 'arg'.
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> getNewKeywordPartBodyName [
	^ self request: 'Enter keyword part name without the ending :' initialAnswer: 'with'.
]

{ #category : 'services' }
StMethodNameEditorPresenter >> getParametersOrder [
	^ argumentsList items collect: [ :arg | arg newName ]
]

{ #category : 'to be pushed to presenter' }
StMethodNameEditorPresenter >> inform: aString [

	self application inform: aString
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> initializeAddButton [

	addButton := self newButton.
	addButton
		addStyle: 'small';
		label: '+';
		action: [
			argumentsList items
				ifEmpty: [ self addArgumentToUnarySelector ]
				ifNotEmpty: [ self addArgumentToKeywordSelector: argumentsList items last ].
			self updateReorderButtonStatus. ].
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> initializeArgumentsList [

	argumentsList := self newList.
	argumentsList addStyle: 'rows8'.
	argumentsList whenModelChangedDo: [ :model |
		model ifEmpty: [
			upButton disable.
			downButton disable ] ].
	argumentsList 
		items: (methodName arguments collect: [ :arg | RBArgumentName name: arg ]);
		actions: self argumentsListActions.
		
	argumentsList items ifNotEmpty: [ argumentsList selectIndex: 1 ]
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> initializeButtons [

	upButton := self newButton.
	upButton
		addStyle: 'small';
		label: 'Up';
		action: [ self pushUpSelectedArgument ].
	downButton := self newButton.
	downButton
		addStyle: 'small';
		label: 'Dn';
		action: [ self pushDownSelectedArgument ].

	args size < 2 ifFalse: [ ^ self ].
	upButton disable.
	downButton disable
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> initializeDialogWindow: aModalPresenter [

	aModalPresenter
		initialExtent: 600 @ 300 ;
		title: 'Method name editor', (methodName selector
			ifNil: [ '' ]
			ifNotNil: [ :selector | ' : "', selector, '"' ]);		
		addButton: 'Cancel' do: [ :presenter | presenter beCancel; close ];
		addDefaultButton: 'Rename' do: [ :presenter | self renameMethodAndClose: presenter ];
		whenOpenedDo: [ selectorInput takeKeyboardFocus; selectAll ]
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> initializePresenters [
	
	selectorInput := self newTextInput.
	selectorInput whenTextChangedDo: [ :text | self updateLabel ].
	selectorInput editable: self canEditName.

	previewResult := self newLabel.

	self 
		initializeButtons;
		initializeArgumentsList;
		initializeAddButton.
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> insertionIndexAfter: anArgument [
	"Answer the index where a new argument is inserted after anArgument,
	matching the copyUpThrough:/copyAfter: semantics (end of the list when
	anArgument is not found)."

	^ (argumentsList items indexOf: anArgument ifAbsent: [ argumentsList items size ]) + 1
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> invalidArgNames [
	^ invalidArgNames ifNil: [ invalidArgNames := { } ]
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> invalidArgNames: aSet [
	invalidArgNames := aSet
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> methodName [

	^ methodName
]

{ #category : 'utilities' }
StMethodNameEditorPresenter >> newArgName: baseName [

	| index newString |
	newString := baseName.
	newString := newString select: [ :each | each isAlphaNumeric ].
	(#('self' 'super' 'thisProcess') includes: newString) 
		ifTrue: [ newString := '' ].
	newString size isZero ifTrue: [ newString := 'anObject' ].
	newString first isLetter not 
		ifTrue: [ newString :=  'a', newString  ].
	index := 0.
	[ self invalidArgNames, (self newArgs collect: [:each | each name]) includes: newString ]
		whileTrue:
			[index := index + 1.
			newString := newString , index printString].
	^ newString
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> newArgs [
	^ argumentsList items select: [ :e | (args includes: e name) not ]
]

{ #category : 'accessing - ui' }
StMethodNameEditorPresenter >> previewResult [
	^ previewResult
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> pushDownSelectedArgument [
	| selectedIndex |
	
	selectedIndex := argumentsList selection selectedIndex.
	
	selectedIndex = 0
		ifTrue: [ ^ self inform: 'There is not argument selected.' ].
	selectedIndex = 1
		ifTrue: [ ^ self inform: 'The first argument (method name) cannot be moved.' ].
	selectedIndex = argumentsList items size
		ifTrue: [ ^ self inform: 'The argument is already the last of the list.' ].
	
	argumentsList items: (argumentsList items 
		swap: selectedIndex 
		with: selectedIndex + 1).
	self swapSelectorKeywords: selectedIndex with: selectedIndex + 1.
	argumentsList selectIndex: selectedIndex + 1.
	self updateLabel
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> pushUpSelectedArgument [
	| selectedIndex |
	
	selectedIndex := argumentsList selection selectedIndex.
	selectedIndex = 0
		ifTrue: [ ^ self inform: 'There is not argument selected.' ].
	selectedIndex = 1
		ifTrue: [ ^ self inform: 'The argument is already the first of the list.' ].
	selectedIndex = 2
		ifTrue: [ ^ self inform: 'The first position is reserved for the method name.' ].
	
	argumentsList items: (argumentsList items
		swap: selectedIndex 
		with: selectedIndex - 1).
	self swapSelectorKeywords: selectedIndex with: selectedIndex - 1.
	argumentsList selectIndex: selectedIndex - 1.
	self updateLabel
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> removeArgument: anItem [

	| selectedIndex |

	selectedIndex := argumentsList selection selectedIndex.
	argumentsList items: (argumentsList items copyUpTo: anItem), (argumentsList items copyAfter: anItem).
	argumentsList selectIndex: selectedIndex - 1.
	self updateLabel.
	self updateReorderButtonStatus.

]

{ #category : 'actions' }
StMethodNameEditorPresenter >> renameArgument: anItem [

	| argName selectedIndex |

	selectedIndex := argumentsList selection selectedIndex.
	argName := self request: 'Enter default name of argument' initialAnswer: anItem asString.
	argName ifNil: [ CmCommandAborted signal ].
	(self invalidArgNames includes: argName) ifTrue: [
		self inform: 'It''s a invalid name'.
		CmCommandAborted signal ].
	anItem newName: argName.
	argumentsList items: (argumentsList items copyUpTo: anItem), {anItem}, (argumentsList items copyAfter: anItem).
	argumentsList selectIndex: selectedIndex.
	self updateLabel
]

{ #category : 'services' }
StMethodNameEditorPresenter >> renameMap [

	^ argumentsList items select: [ :arg | arg hasNewName ]
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> renameMethodAndClose: presenter [

	methodName
		arguments: self getParametersOrder;
		selector: selectorInput text;
		newArgs: self newArgs;
		renameMap: self renameMap;
		permutation: self computePermutation.
	
	presenter
		beOk;
		close
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> request: aString initialAnswer: aSecondString [

	^ requestor
		  ifNil: [
				  self application newRequest
					  title: 'Information needed';
					  message: aString;
					  text: aSecondString;
					  openModal ]
		  ifNotNil: [ requestor label ]
]

{ #category : 'accessing' }
StMethodNameEditorPresenter >> requestor: aMockObject [ 
	requestor := aMockObject
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> requestorLabel: aString text: aSecondString [

	^ requestor 
		ifNil: [
			self application newRequest
				title: 'Information needed';
				label: aString;
				text: aSecondString;
				openModal ]
			ifNotNil: [ 
				requestor 
					label: aString ; 
					text: aSecondString;
					openModal
			]
]

{ #category : 'accessing - ui' }
StMethodNameEditorPresenter >> selectorInput [
	^ selectorInput
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> selectorTextWithKeywordPart: aKeywordPart insertedBefore: anIndex [
	"Answer the current selector text with aKeywordPart inserted at anIndex
	among its keyword parts, so the keyword sits next to its argument."

	| parts |
	parts := (self selectorInput text asSymbol keywords) asOrderedCollection.
	parts add: aKeywordPart beforeIndex: anIndex.
	^ parts inject: '' into: [ :acc :each | acc , each ]
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> setModelBeforeInitialization: aRBMethodName [
	methodName := aRBMethodName.
	args := methodName arguments copy
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> swapSelectorKeywords: aFirst with: aSecond [
	"Swap two keyword parts of the current selector so the keyword order follows the reordered arguments."
	| selectorText parts |

	selectorText := self selectorInput text.
	selectorText ifNil: [ ^ self ].
	parts := selectorText asSymbol keywords.
	(parts isNil or: [ parts size ~= argumentsList items size ])
		ifTrue: [ ^ self ].
	parts swap: aFirst with: aSecond.
	self selectorInput text: (parts inject: '' into: [ :acc :each | acc , each ])
]

{ #category : 'accessing - ui' }
StMethodNameEditorPresenter >> upButton [
	^ upButton
]

{ #category : 'actions' }
StMethodNameEditorPresenter >> updateLabel [
	"Update the new method name to display to the user when the user change 
	 its name or order of the arguments."

	previewResult label: (RBMethodName
		selector: (self selectorInput text ifNil: [''])
		arguments: (argumentsList items collect: #newName) ) methodName
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> updatePresenter [

	selectorInput text: methodName selector.
	previewResult label: methodName methodName
]

{ #category : 'initialization' }
StMethodNameEditorPresenter >> updateReorderButtonStatus [
	"Method name editor dialog up/down buttons should be disabled with < 2 arguments"

	argumentsList items size < 2 
		ifTrue: [
			upButton disable.
			downButton disable ]
		ifFalse: [  
			upButton enable.
			downButton enable ]

]
