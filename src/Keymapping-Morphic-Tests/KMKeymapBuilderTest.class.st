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
KMKeymapBuilderTest >> testEditingPragmaUpdatesShortcutImmediately [

	KMPragmaKeymapBuilder uniqueInstance reset.
	[
		self class class compile: 'tmpLiveEditKeymap: aBuilder
	<keymap>
	(aBuilder shortcut: #tmpLiveEdit)
		category: #TestingLiveEdit
		default: $p ctrl
		do: [ :t | ]'.
		self
			assert: ((KMRepository default categoryForName: #TestingLiveEdit) keymapNamed: #tmpLiveEdit) shortcut
			equals: $p ctrl.

		self class class compile: 'tmpLiveEditKeymap: aBuilder
	<keymap>
	(aBuilder shortcut: #tmpLiveEdit)
		category: #TestingLiveEdit
		default: $r ctrl
		do: [ :t | ]'.
		self
			assert: ((KMRepository default categoryForName: #TestingLiveEdit) keymapNamed: #tmpLiveEdit) shortcut
			equals: $r ctrl ]
		ensure: [
			(self class class includesSelector: #tmpLiveEditKeymap:) ifTrue: [
				self class class removeSelector: #tmpLiveEditKeymap: ] ]
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testPragmaKeymapBuilderIsSubscribedToCodeChanges [
	"Test that KMPragmaKeymapBuilder is subscribed to code changes so keymaps are updated when pragma methods are modified"

	self assert: (KMPragmaKeymapBuilder codeChangeAnnouncer subscriptions subscriptions
		anySatisfy: [ :each | each subscriber == KMPragmaKeymapBuilder ])
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testResetPreservesExistingKeymapsOnBrokenPragma [

	| builder |
	builder := KMPragmaKeymapBuilder uniqueInstance.
	builder reset.
	self assert: ((KMRepository default categoryForName: #TextMorph) hasKeymapNamed: #accept).

	[
		self
			should: [
				self class class compile: 'tmpBrokenKeymap: aBuilder
	<keymap>
	self error: ''broken keymap pragma''' ]
			raise: Error.
		self assert: ((KMRepository default categoryForName: #TextMorph) hasKeymapNamed: #accept) ]
		ensure: [
			(self class class includesSelector: #tmpBrokenKeymap:) ifTrue: [
				self class class removeSelector: #tmpBrokenKeymap: ].
			builder reset ]
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testResetPreservesManualBindingOnDifferentPlatform [

	| builder registration category |
	KMRepository default
		initializeKeymap: #sharedShortcut
		executingOn: $m ctrl
		doing: [ :receiver | ]
		inCategory: #Testing
		platform: #MacOSX.

	builder := KMPragmaKeymapBuilder new.
	registration := PragmaMenuAndShortcutRegistration model: builder.
	(registration shortcut: #sharedShortcut)
		category: #Testing
		default: $p ctrl
		do: [ :receiver | ].
	builder interpretRegistration: registration.

	category := KMRepository default categoryForName: #Testing.
	self assert: ((category entriesAt: #all) hasKeymapNamed: #sharedShortcut).
	self assert: ((category entriesAt: #MacOSX) hasKeymapNamed: #sharedShortcut).

	builder reset.

	self deny: ((category entriesAt: #all) hasKeymapNamed: #sharedShortcut).
	self assert: ((category entriesAt: #MacOSX) hasKeymapNamed: #sharedShortcut)
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testResetPreservesUnchangedCustomShortcut [

	| builder category entry originalShortcut |
	builder := KMPragmaKeymapBuilder uniqueInstance.
	builder reset.
	category := KMRepository default categoryForName: #TextMorph.
	entry := category keymapNamed: #accept.
	originalShortcut := entry shortcut.
	entry shortcut: $q ctrl.

	[
		builder reset.
		self assert: (category keymapNamed: #accept) shortcut equals: $q ctrl ]
		ensure: [
			entry shortcut: originalShortcut.
			builder reset ]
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

{ #category : 'tests' }
KMKeymapBuilderTest >> testRemovingClassWithKeymapPragmaRemovesShortcutImmediately [

	| tmpClass |
	KMPragmaKeymapBuilder uniqueInstance reset.
	tmpClass := Object << #TmpRemovedKeymapClassTest package: 'Keymapping-Morphic-Tests'; install.
	[
		tmpClass class compile: 'tmpRemovedClassKeymap: aBuilder
	<keymap>
	(aBuilder shortcut: #tmpRemovedClassShortcut)
		category: #TestingRemovedClass
		default: $k ctrl
		do: [ :t | ]'.
		self assert: ((KMRepository default categoryForName: #TestingRemovedClass) hasKeymapNamed: #tmpRemovedClassShortcut).

		tmpClass removeFromSystem.
		self deny: ((KMRepository default categoryForName: #TestingRemovedClass) hasKeymapNamed: #tmpRemovedClassShortcut) ]
		ensure: [
			tmpClass isObsolete ifFalse: [ tmpClass removeFromSystem ] ]
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testRemovingPragmaFromMethodRemovesShortcutImmediately [

	KMPragmaKeymapBuilder uniqueInstance reset.
	[
		self class class compile: 'tmpRemovedPragmaKeymap: aBuilder
	<keymap>
	(aBuilder shortcut: #tmpRemovedPragmaShortcut)
		category: #TestingRemovedPragma
		default: $l ctrl
		do: [ :t | ]'.
		self assert: ((KMRepository default categoryForName: #TestingRemovedPragma) hasKeymapNamed: #tmpRemovedPragmaShortcut).

		self class class compile: 'tmpRemovedPragmaKeymap: aBuilder
	(aBuilder shortcut: #tmpRemovedPragmaShortcut)
		category: #TestingRemovedPragma
		default: $l ctrl
		do: [ :t | ]'.
		self deny: ((KMRepository default categoryForName: #TestingRemovedPragma) hasKeymapNamed: #tmpRemovedPragmaShortcut) ]
		ensure: [
			(self class class includesSelector: #tmpRemovedPragmaKeymap:) ifTrue: [
				self class class removeSelector: #tmpRemovedPragmaKeymap: ] ]
]

{ #category : 'tests' }
KMKeymapBuilderTest >> testResetRemovesPartialRegistrationsWhenLaterShortcutHasNoDefault [

	| builder registration |
	builder := KMPragmaKeymapBuilder new.
	registration := PragmaMenuAndShortcutRegistration model: builder.
	(registration shortcut: #partialValidShortcut)
		category: #TestingPartial
		default: $p ctrl
		do: [ :receiver | ].
	(registration shortcut: #partialMissingDefault)
		category: #TestingPartial;
		do: [ :receiver | ].

	self should: [ builder interpretRegistration: registration ] raise: Error.
	self assert: ((KMRepository default categoryForName: #TestingPartial) hasKeymapNamed: #partialValidShortcut).

	builder reset.
	self deny: ((KMRepository default categoryForName: #TestingPartial) hasKeymapNamed: #partialValidShortcut)
]
