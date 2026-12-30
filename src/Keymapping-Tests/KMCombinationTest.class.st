"
SUnit tests for key combinations
"
Class {
	#name : 'KMCombinationTest',
	#superclass : 'AbstractKeymappingTest',
	#category : 'Keymapping-Tests',
	#package : 'Keymapping-Tests'
}

{ #category : 'tests' }
KMCombinationTest >> testChoiceEqualityAndHashContract [

	| emptyChoice choiceA choiceB reorderedChoice choiceC morph |
	emptyChoice := KMKeyCombinationChoice withShortcuts: #(  ).
	choiceA := $a command | $b ctrl.
	choiceB := $a command | $b ctrl.
	reorderedChoice := $b ctrl | $a command.
	choiceC := $b ctrl | $c alt.
	self assert: emptyChoice equals: emptyChoice.
	self assert: choiceA equals: choiceB.
	self assert: choiceA hash equals: choiceB hash.
	self assert: choiceA equals: reorderedChoice.
	self assert: choiceA hash equals: reorderedChoice hash.
	self deny: choiceA equals: $a command.
	self deny: $a command equals: choiceA.
	self deny: choiceA equals: choiceC.
	self deny: choiceA equals: nil.

	morph := Morph new.
	morph bindKeyCombination: choiceA toAction: [ ].
	self assert: (morph kmDispatcher keymapForShortcut: $a command) isNotNil.
	self assert: (morph kmDispatcher keymapForShortcut: $b ctrl) isNotNil.
	morph removeKeyCombination: $b ctrl.
	self assert: (morph kmDispatcher keymapForShortcut: $a command) isNil
]

{ #category : 'tests' }
KMCombinationTest >> testCombinationOfSimpleShortcuts [

	| shortcut otherShortcut combination |
	shortcut := $a command.
	otherShortcut := $b ctrl.
	combination := shortcut | otherShortcut.
	self assert: (combination includes: shortcut).
	self assert: (combination includes: otherShortcut).
	self assert: ((combination collect: [:each | each platform]) allSatisfy: [ :p | p = #all ])
]

{ #category : 'tests' }
KMCombinationTest >> testCombinationSeveralShortcuts [
	| shortcut platforms |
	platforms := Set new.

	shortcut := $a command mac | $a ctrl win | $a ctrl unix | $a alt.
	shortcut combinationsDo: [ :c | platforms add: c platform ].
	self assert: (platforms includes: #MacOSX).
	self assert: (platforms includes: #Windows).
	self assert: (platforms includes: #Unix).
	self assert: (platforms includes: #all)
]

{ #category : 'tests' }
KMCombinationTest >> testMacDependentShortcut [
	| shortcut |
	shortcut := $a ctrl mac.

	self assert: shortcut shortcut equals: $a ctrl.

	self assert: shortcut platform equals: #MacOSX
]

{ #category : 'tests' }
KMCombinationTest >> testMacMetaShouldBeCmd [
	OSPlatform current isMacOS ifFalse: [ ^ self skip ].
	self assert: $n meta equals: $n command.
	self assert: $n command equals: $n meta.
	self assert: $n meta shift equals: $n command shift.
	self assert: $n command shift equals: $n meta shift
]

{ #category : 'tests' }
KMCombinationTest >> testPlatformDependentShortcut [
	| shortcut |
	shortcut := $a ctrl win.

	self assert: shortcut shortcut equals: $a ctrl.

	self assert: shortcut platform equals: #Windows
]

{ #category : 'tests' }
KMCombinationTest >> testShortcutIsSimpleCombination [
	| shortcut |
	shortcut := $a command.
	self assert: (shortcut includes: shortcut).
	self assert: shortcut shortcut equals: shortcut
]

{ #category : 'tests' }
KMCombinationTest >> testUnixDependentShortcut [
	| shortcut |
	shortcut := $a ctrl unix.

	self assert: shortcut shortcut equals: $a ctrl.

	self assert: shortcut platform equals: #Unix
]

{ #category : 'tests' }
KMCombinationTest >> testWindowsAndUnixMetaShouldBeCtrl [
	OSPlatform current isMacOS ifTrue: [ ^ self skip ].
	self assert: $n meta equals: $n ctrl.
	self assert: $n ctrl equals: $n meta.
	self assert: $n meta shift equals: $n ctrl shift.
	self assert: $n ctrl shift equals: $n meta shift
]

{ #category : 'tests' }
KMCombinationTest >> testWindowsDependentShortcut [
	| shortcut |
	shortcut := $a ctrl win.

	self assert: shortcut shortcut equals: $a ctrl.

	self assert: shortcut platform equals: #Windows
]
