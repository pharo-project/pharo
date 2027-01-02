"
I test what happens to the search dialog of a command, and to the keyboard focus, when its browser is closed.

The command goes on only once its dialog is closed, so what a test does meanwhile is given to `#prepare:andDo:`:

	self prepare: self findClassCommand andDo: [ browser close ]
"
Class {
	#name : 'ClySearchDialogTest',
	#superclass : 'TestCase',
	#instVars : [
		'browser',
		'otherBrowser',
		'dialog'
	],
	#category : 'Calypso-SystemTools-FullBrowser-Tests',
	#package : 'Calypso-SystemTools-FullBrowser-Tests'
}

{ #category : 'helpers' }
ClySearchDialogTest >> assertDialogOf: aCommand closesAfter: aBlock [

	| dialogIsOpen |
	self prepare: aCommand andDo: [
		aBlock value.
		dialogIsOpen := dialog isInWorld ].

	self deny: dialogIsOpen.
	self assert: self keyboardFocus isInWorld
]

{ #category : 'helpers' }
ClySearchDialogTest >> findClassCommand [

	^ ClyFindClassCommand new
		  context: browser createCommandContext;
		  yourself
]

{ #category : 'helpers' }
ClySearchDialogTest >> keyboardFocus [

	^ self currentWorld activeHand keyboardFocus
]

{ #category : 'helpers' }
ClySearchDialogTest >> openBrowserInTab [
	"Put browser in a second tab of the window of otherBrowser"

	browser close.
	browser := ClyFullBrowserMorph on: ClyNavigationEnvironment currentImage.
	browser ensureInitialState.
	browser openInWindow: otherBrowser window
]

{ #category : 'helpers' }
ClySearchDialogTest >> prepare: aCommand andDo: aBlock [
	"The dialog is closed after aBlock in any case, otherwise a failing test would wait for ever. So the command is always aborted.
	The UI process evaluates aBlock, and it may be another process than the one of the test: wait for its end"

	| done |
	done := Semaphore new.
	self currentWorld announcer
		when: WindowOpened
		do: [ :announcement |
			dialog := announcement window.
			self currentWorld defer: [ [ aBlock ensure: [ dialog delete ] ] ensure: [ done signal ] ] ]
		for: self.
	self should: [ aCommand prepareFullExecution ] raise: CmCommandAborted.
	done wait
]

{ #category : 'running' }
ClySearchDialogTest >> setUp [

	super setUp.
	otherBrowser := ClyFullBrowserMorph open.
	browser := ClyFullBrowserMorph open
]

{ #category : 'running' }
ClySearchDialogTest >> tearDown [

	self currentWorld announcer unsubscribe: self.
	browser close.
	otherBrowser close.
	super tearDown
]

{ #category : 'tests' }
ClySearchDialogTest >> testClosingAClosedBrowserDoesNothing [

	browser close.
	self assert: browser window isNil.

	browser close
]

{ #category : 'tests' }
ClySearchDialogTest >> testClosingTheBrowserClosesTheDialog [

	self assertDialogOf: self findClassCommand closesAfter: [ browser close ]
]

{ #category : 'tests' }
ClySearchDialogTest >> testClosingTheBrowserClosesTheDialogToMergeAVariable [

	| context |
	browser close.
	browser := ClyFullBrowserMorph openOnClass: self class.
	browser
		switchToVariables;
		selectVariableNamed: #dialog.
	context := browser methodGroupView createSelectionContext.
	self assert: context lastSelectedVariable name equals: #dialog.

	self
		assertDialogOf: (SycMergeVariableCommand new
			 context: context;
			 yourself)
		closesAfter: [ browser close ]
]

{ #category : 'tests' }
ClySearchDialogTest >> testClosingTheDialogGivesTheFocusBackToTheBrowser [

	| focus focusIsInDialog |
	"A browser takes the focus in the cycle after it opens"
	self currentWorld doOneCycle.
	focus := self keyboardFocus.
	self assert: (focus hasOwner: browser).
	self prepare: self findClassCommand andDo: [ focusIsInDialog := self keyboardFocus hasOwner: dialog ].

	self assert: focusIsInDialog.
	self assert: self keyboardFocus identicalTo: focus
]

{ #category : 'tests' }
ClySearchDialogTest >> testClosingTheDialogRemovesItsSubscriptions [

	| windows numbersOfSubscriptions |
	self openBrowserInTab.
	windows := browser ownerChain select: [ :each | each isSystemWindow ].
	self assert: windows size equals: 2.
	numbersOfSubscriptions := windows collect: [ :each | each announcer numberOfSubscriptions ].
	self prepare: self findClassCommand andDo: [ dialog close ].

	self assert: (windows collect: [ :each | each announcer numberOfSubscriptions ]) equals: numbersOfSubscriptions
]

{ #category : 'tests' }
ClySearchDialogTest >> testClosingTheTabOfTheBrowserClosesTheDialog [

	self openBrowserInTab.

	self assertDialogOf: self findClassCommand closesAfter: [ browser close ].
	self assert: otherBrowser isInWorld
]

{ #category : 'tests' }
ClySearchDialogTest >> testClosingTheWindowOfAllTabsClosesTheDialog [

	| group |
	self openBrowserInTab.
	group := browser ownerThatIsA: GroupWindowMorph.
	otherBrowser := ClyFullBrowserMorph open.

	self assertDialogOf: self findClassCommand closesAfter: [ group window close ]
]
