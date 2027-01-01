Class {
	#name : 'CoCompletionEngineTest',
	#superclass : 'CompletionEngineTest',
	#instVars : [
		'messagesHeuristic',
		'variablesHeuristic'
	],
	#category : 'HeuristicCompletion-Tests-Core',
	#package : 'HeuristicCompletion-Tests',
	#tag : 'Core'
}

{ #category : 'testing' }
CoCompletionEngineTest class >> shouldInheritSelectors [

	^ true
]

{ #category : 'testing' }
CoCompletionEngineTest >> hasBindingOf: aSymbol [
	^ false
]

{ #category : 'helpers' }
CoCompletionEngineTest >> openDetail [
	"Open the completion menu with its detail, and answer the detail. It gets its position when the menu is drawn."

	| menu |
	editor textArea openInWorld: world.
	interactionEngine openMenu.
	menu := world submorphs detect: [ :morph | morph isKindOf: NECMenuMorph ].
	NECPreferences showCompletionDetails ifFalse: [ menu showDetail ].
	self drawWorld.
	^ menu submorphs detect: [ :morph | morph isKindOf: NECDetailMorph ]
]

{ #category : 'running' }
CoCompletionEngineTest >> setUp [

	super setUp.
	"Run with the default heuristics only: a package such as the completion history may have added its own to the shared lists, which would make the results depend on what happened before in the image."
	messagesHeuristic := CoASTHeuristicsResultSetBuilder messagesHeuristic.
	variablesHeuristic := CoASTHeuristicsResultSetBuilder variablesHeuristic.
	CoASTHeuristicsResultSetBuilder
		initializeMessagesHeuristic;
		initializeVariablesHeuristic
]

{ #category : 'running' }
CoCompletionEngineTest >> tearDown [

	CoASTHeuristicsResultSetBuilder
		messagesHeuristic: messagesHeuristic;
		variablesHeuristic: variablesHeuristic.
	super tearDown
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testCmdCtrlLeft [

	self setEditorTextWithCaret: 'self asOrder|ed'.

	editor textArea openInWorld: world.
	interactionEngine openMenu.
	"Force the drawing of the menu, so the detail can get its position..."
	self drawWorld.

	editor keyDown:
		((self keyboardEventFor: Character arrowLeft) buttons:
			 KMModifier meta eventCode).

	self assert: self editorTextWithCaret equals: 'self |asOrdered'.
	self assert: interactionEngine isMenuOpen.

	editor keyDown:
		((self keyboardEventFor: Character arrowLeft) buttons:
			 KMModifier meta eventCode).

	self assert: self editorTextWithCaret equals: '|self asOrdered'.
	self deny: interactionEngine isMenuOpen
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testCmdCtrlRight [

	self setEditorTextWithCaret: 'self asOrder|ed trac'.

	editor textArea openInWorld: world.
	interactionEngine openMenu.
	"Force the drawing of the menu, so the detail can get its position..."
	self drawWorld.

	editor keyDown:
		((self keyboardEventFor: Character arrowRight) buttons:
			 KMModifier meta eventCode).

	self assert: self editorTextWithCaret equals: 'self asOrdered| trac'.
	self assert: interactionEngine isMenuOpen.

	editor keyDown:
		((self keyboardEventFor: Character arrowRight) buttons:
			 KMModifier meta eventCode).

	self assert: self editorTextWithCaret equals: 'self asOrdered trac|'.
	self deny: interactionEngine isMenuOpen
]

{ #category : 'tests' }
CoCompletionEngineTest >> testCompleteSuper [

	| entries |
	"Unary"
	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'postCopy ^ super |'.
	self assert: interactionEngine completionToken equals: ''.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self assert: entries first contents equals: 'postCopy'.

	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'postCopy ^ super po|'.
	self assert: interactionEngine completionToken equals: 'po'.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self assert: entries first contents equals: 'postCopy'.

	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'postCopy ^ super xx|'.
	self assert: interactionEngine completionToken equals: 'xx'.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self deny: entries first contents equals: 'postCopy'.

	"Binary"
	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: '= aaa ^ super |'.
	self assert: interactionEngine completionToken equals: ''.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self assert: entries first contents equals: '= aaa'.

	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: '= aaa ^ super xx|'.
	self assert: interactionEngine completionToken equals: 'xx'.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self deny: entries first contents equals: '= aaa'.

	"Keyword"
	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'at: bbb put: ccc ^ super |'.
	self assert: interactionEngine completionToken equals: ''.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self assert: entries first contents equals: 'at: bbb put: ccc'.

	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'at: bbb put: ccc ^ super a|'.
	self assert: interactionEngine completionToken equals: 'a'.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self assert: entries first contents equals: 'at: bbb put: ccc'.

	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'at: bbb put: ccc ^ super xx|'.
	self assert: interactionEngine completionToken equals: 'xx'.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self deny: entries first contents equals: 'at: bbb put: ccc'.

	"Message unknown in superclass, so does not appear in super completion"
	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'notARedefinition ^ super |'.
	self assert: interactionEngine completionToken equals: ''.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self deny: entries first contents equals: 'notARedefinition'.

	interactionEngine menuClosed. "clear the controler"
	self setEditorTextWithCaret: 'notARedefinition ^ super notARedefinitio|'.
	self assert: interactionEngine completionToken equals: 'notARedefinitio'.
	interactionEngine context completionClass: Point.
	entries := interactionEngine context entries.
	self assertEmpty: entries
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testDetailStaysInTheWorldOfTheEditor [
	"The detail is placed against the bottom of the world of the test, not of the current world."

	world extent: 1024 @ 600.
	self setEditorTextWithCaret: 'self asOrder|ed'.
	editor textArea position: 10 @ (world height - NECDetailMorph height + 50).

	self assert: self openDetail bounds bottom <= world bottom
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testDetailUsesTheRoomOfTheWorldOfTheEditor [
	"The world of the test is wider than the current world, so the detail has room on the right of the menu only in the world of the test."

	| detail |
	world extent: self currentWorld width + 2000 @ 768.
	self setEditorTextWithCaret: 'self asOrder|ed'.
	editor textArea position: self currentWorld width @ 10.

	detail := self openDetail.

	self assert: detail left > detail owner left
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testEndClosesCompletionContext [

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size - 5.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	editor keystroke: (self keyboardEventFor: Character end).

	self deny: interactionEngine hasCompletionContext
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testEndGoesToEndOfLine [

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size - 5.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	editor keyDown: (self keyboardEventFor: Character end).

	self assert: editor caret equals: text size + 1
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testExitingWordClosesCompletionContext [

	self setEditorTextWithCaret: 'self mEthOdThatDoesNotExis|t toto'.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	self assert: interactionEngine hasCompletionContext.
	self assert: self editorTextWithCaret equals: 'self mEthOdThatDoesNotExis|t toto'.
	self assert: interactionEngine completionToken equals: 'mEthOdThatDoesNotExis'.
	editor keyDown: (self keyboardEventFor: Character arrowRight).
	self assert: self editorTextWithCaret equals: 'self mEthOdThatDoesNotExist| toto'.
	self assert: interactionEngine completionToken equals: 'mEthOdThatDoesNotExist'.
	self assert: interactionEngine hasCompletionContext.
	editor keyDown: (self keyboardEventFor: Character arrowRight).
	self assert: self editorTextWithCaret equals: 'self mEthOdThatDoesNotExist |toto'.
	self assert: interactionEngine completionToken equals: ''.
	self deny: interactionEngine hasCompletionContext.

	self setEditorTextWithCaret: 'self m|EthOdThatDoesNotExist toto'.
	interactionEngine openMenu.

	self assert: interactionEngine hasCompletionContext.
	self assert: self editorTextWithCaret equals: 'self m|EthOdThatDoesNotExist toto'.
	self assert: interactionEngine completionToken equals: 'm'.
	editor keyDown: (self keyboardEventFor: Character arrowLeft).
	self assert: self editorTextWithCaret equals: 'self |mEthOdThatDoesNotExist toto'.
	self assert: interactionEngine completionToken equals: ''.
	self assert: interactionEngine hasCompletionContext.
	editor keyDown: (self keyboardEventFor: Character arrowLeft).
	self assert: self editorTextWithCaret equals: 'self| mEthOdThatDoesNotExist toto'.
	self assert: interactionEngine completionToken equals: 'self'.
	self deny: interactionEngine hasCompletionContext
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testHomeClosesCompletionContext [

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size - 5.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	editor keystroke: (self keyboardEventFor: Character home).

	self deny: interactionEngine hasCompletionContext
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testHomeGoesToStartOfLine [

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size - 5.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	editor keyDown: (self keyboardEventFor: Character home).

	self assert: editor caret equals: 1
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testInitialCompletionEngineHasNoContext [

	"If we did no interaction, no completion context should be initialized"

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size + 1.

	self deny: interactionEngine hasCompletionContext
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testLeftWithoutResultsBroadensSelection [

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size + 1.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	editor keyDown: (self keyboardEventFor: Character arrowLeft).

	self assert: interactionEngine context completionToken equals: 'mEthOdThatDoesNotExis'
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testLeftWithoutResultsDoesNotCloseContext [

	| text firstContext |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size + 1.

	editor textArea openInWorld: world.
	interactionEngine openMenu.
	firstContext := interactionEngine context.

	editor keyDown: (self keyboardEventFor: Character arrowLeft).

	self assert: interactionEngine context equals: firstContext
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testOpenMenuCreatesCompletionContext [

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size + 1.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	self assert: interactionEngine hasCompletionContext
]

{ #category : 'tests - keyboard' }
CoCompletionEngineTest >> testTabInsertsUpToNextWord [
	"Tab completes the selected entry one camel-case word at a time, and on its last word inserts it whole and closes the menu.
	The test selects asOrderedCollection explicitly: the order of the entries beginning with the token is the fetch order, so the first one may have more words left (asOrderedCollectionNotNeeded)."

	| firstText firstMenuOpen secondText secondMenuOpen |
	self setEditorTextWithCaret: 'self asOrd|'.
	editor textArea openInWorld.
	"The menu opens in the world: keep the UI process from drawing it, and so fetching entries, while this process fetches them too"
	[
		interactionEngine openMenu.
		editor keyDown: (self keyboardEventFor: Character tab).
		firstText := self editorTextWithCaret.
		firstMenuOpen := interactionEngine isMenuOpen.
		interactionEngine menuMorph selectedIndex:
			(interactionEngine context entries findFirst: [ :each | each contents = #asOrderedCollection ]).
		editor keyDown: (self keyboardEventFor: Character tab).
		secondText := self editorTextWithCaret.
		secondMenuOpen := interactionEngine isMenuOpen ] valueUnpreemptively.

	self assert: firstText equals: 'self asOrdered|'.
	self assert: firstMenuOpen.
	self assert: (secondText beginsWith: 'self asOrderedCollection').
	self deny: secondMenuOpen
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testTypeCharacterWithoutResultsDoesNotCloseContext [

	| text firstContext |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size + 1.

	editor textArea openInWorld: world.
	interactionEngine openMenu.
	firstContext := interactionEngine context.

	editor keystroke: (self keyboardEventFor: $a).

	self assert: interactionEngine context equals: firstContext
]

{ #category : 'tests - interaction' }
CoCompletionEngineTest >> testTypeCharacterWithoutResultsNarrowsSelection [

	| text |
	text := 'self mEthOdThatDoesNotExist'.
	self
		setEditorText: text;
		selectAt: text size + 1.

	editor textArea openInWorld: world.
	interactionEngine openMenu.

	editor keystroke: (self keyboardEventFor: $a).

	self assert: interactionEngine context completionToken equals: 'mEthOdThatDoesNotExist' , 'a'
]
