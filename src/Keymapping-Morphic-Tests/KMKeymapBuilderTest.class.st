"
SUnit tests for key map builder
"
Class {
	#name : 'KMKeymapBuilderTest',
	#superclass : 'AbstractKeymappingTest',
	#category : 'Keymapping-Morphic-Tests',
	#package : 'Keymapping-Morphic-Tests'
}

{ #category : 'tests' }
KMKeymapBuilderTest >> testAddKeymapCreatesCategory [
	self assertEmpty: KMRepository default categories.

	KMRepository default
		initializeKeymap: #test
		executingOn: $r ctrl , $r asKeyCombination , $r asKeyCombination
		doing: [ :receiver | "nothing" ]
		inCategory: #Testing
		platform: #all.

	self assert: (KMRepository default includesCategoryNamed: #Testing).
	self assert: KMRepository default categories size equals: 1
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testAddKeymapCreatesShortcut [
	KMRepository default
		initializeKeymap: #test
		executingOn: $r ctrl, $r asKeyCombination, $r asKeyCombination
		doing: [ :receiver | "nothing" ]
		inCategory: #Testing
		platform: #all.

	self assert: (KMRepository default categoryForName: #Testing) allEntries size equals: 1
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testAttachKeymapAndExecuteExecutes [
	| executed morphToTest |
	executed := false.

	KMFactory keymapContainer
		initializeKeymap: #test
		executingOn: $a asKeyCombination, $a asKeyCombination, $a asKeyCombination
		doing: [ :receiver | executed := true ]
		inCategory: #Testing
		platform: #all.

	"KMFactory keymapContainer attachCategoryName: #Testing to: Morph."

	morphToTest := Morph new.
	morphToTest attachKeymapCategory: #Testing.

	{self eventKey: $a. self eventKey: $a. self eventKey: $a}
		do: [:e | morphToTest dispatchKeystrokeForEvent: e].

	self assert: executed
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testPragmaKeymapBuilderIsSubscribedToCodeChanges [

	self assert: (KMPragmaKeymapBuilder codeChangeAnnouncer subscriptions subscriptions
		anySatisfy: [ :each | each subscriber == KMPragmaKeymapBuilder ])
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testResetRemovesStalePragmaKeymaps [

	| builder registration |
	KMRepository default
		initializeKeymap: #manualShortcut
		executingOn: $m ctrl
		doing: [ :receiver | ]
		inCategory: #Testing
		platform: #all.

	builder := KMPragmaKeymapBuilder new.
	registration := PragmaMenuAndShortcutRegistration model: builder.
	(registration shortcut: #pragmaShortcut)
		category: #Testing
		default: $p ctrl
		do: [ :receiver | ].
	builder interpretRegistration: registration.

	self assert: ((KMRepository default categoryForName: #Testing) hasKeymapNamed: #pragmaShortcut).
	self assert: ((KMRepository default categoryForName: #Testing) hasKeymapNamed: #manualShortcut).

	builder reset.

	self deny: ((KMRepository default categoryForName: #Testing) hasKeymapNamed: #pragmaShortcut).
	self assert: ((KMRepository default categoryForName: #Testing) hasKeymapNamed: #manualShortcut)
]
