"
I test the shortcut text that `ToggleWithSymbolMenuItemShortcut` shows in menus.
"
Class {
	#name : 'ToggleWithSymbolMenuItemShortcutTest',
	#superclass : 'TestCase',
	#category : 'Morphic-Tests-Widgets',
	#package : 'Morphic-Tests',
	#tag : 'Widgets'
}

{ #category : 'tests' }
ToggleWithSymbolMenuItemShortcutTest >> testTextShowsTheModifiersAsSymbols [
	"The modifiers are looked up with the names cut out of the key text; Shift comes first"

	| shortcut |
	shortcut := ToggleWithSymbolMenuItemShortcut basicNew initializeOwner: nil keyText: 'cmd+shift+n'.
	self
		assert: shortcut text string
		equals: (Character value: 16r21E7) asString , (Character value: 16r2318) asString , 'N'.
	self deny: (ToggleWithSymbolMenuItemShortcut createSymbolTable keys anySatisfy: [ :each | each isSymbol ])
]
