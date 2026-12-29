"
I test the windows that open a modal dialog with `SystemWindow>>#openModal:`.

`owner` is the window that opens `dialog`, and `other` is one more window of the world. `openModal:` answers only once the dialog is closed, so what a test does meanwhile is given to `#openDialogAndDo:`:

	self openDialogAndDo: [ owner delete ]
"
Class {
	#name : 'SystemWindowTest',
	#superclass : 'TestCase',
	#instVars : [
		'owner',
		'dialog',
		'other'
	],
	#category : 'Morphic-Tests-Widgets',
	#package : 'Morphic-Tests',
	#tag : 'Widgets'
}

{ #category : 'helpers' }
SystemWindowTest >> assertFocusIsInWorld [

	self assert: self currentWorld activeHand keyboardFocus isInWorld
]

{ #category : 'helpers' }
SystemWindowTest >> openDialogAndDo: aBlock [
	"The dialog is closed after aBlock in any case, otherwise a failing test would wait for ever.
	The UI process evaluates aBlock, and it may be another process than the one of the test: wait for its end"

	| done |
	done := Semaphore new.
	dialog onAnnouncement: MorphOpened do: [
		self currentWorld defer: [
			[
				aBlock ensure: [
					dialog
						makeClosable;
						delete ] ] ensure: [ done signal ] ] ].
	owner openModal: dialog.
	done wait
]

{ #category : 'running' }
SystemWindowTest >> setUp [

	super setUp.
	other := (SystemWindow labelled: 'other') openInWorld.
	owner := (SystemWindow labelled: 'owner') openInWorld.
	dialog := SystemWindow labelled: 'dialog'
]

{ #category : 'running' }
SystemWindowTest >> tearDown [

	{
		dialog.
		owner.
		other } do: [ :each | each delete ].
	super tearDown
]

{ #category : 'tests' }
SystemWindowTest >> testClosingTheDialogGivesTheFocusBackToItsOwner [

	| pane focusInDialog |
	pane := Morph new.
	owner addMorph: pane fullFrame: LayoutFrame identity.
	pane takeKeyboardFocus.
	self openDialogAndDo: [ focusInDialog := self currentWorld activeHand keyboardFocus ].

	self deny: focusInDialog identicalTo: pane.
	self assert: owner isTopWindow.
	self assert: self currentWorld activeHand keyboardFocus identicalTo: pane
]

{ #category : 'tests' }
SystemWindowTest >> testClosingTheOwnerClosesItsModalDialog [

	| dialogIsOpen |
	self openDialogAndDo: [
		owner delete.
		dialogIsOpen := dialog isInWorld ].

	self deny: dialogIsOpen.
	self deny: owner isInWorld.
	self assertFocusIsInWorld
]

{ #category : 'tests' }
SystemWindowTest >> testDialogThatRefusesToCloseCanBeClosedAfterItsOwner [

	| dialogIsOpen |
	self openDialogAndDo: [
		dialog makeUnclosable.
		owner delete.
		dialogIsOpen := dialog isInWorld ].

	self assert: dialogIsOpen.
	self deny: dialog isInWorld.
	self assertFocusIsInWorld
]
