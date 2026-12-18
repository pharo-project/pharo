"
I test the table of the symbols that `KMShortcutPrinter` shows for the modifiers.
"
Class {
	#name : 'KMShortcutPrinterSymbolTableTest',
	#superclass : 'TestCase',
	#category : 'Keymapping-Tests',
	#package : 'Keymapping-Tests'
}

{ #category : 'tests' }
KMShortcutPrinterSymbolTableTest >> testModifierNamesAreStrings [
	"The printers look the modifiers up with the names they cut out of the shortcut text, as 'Shift' in 'Shift+Cmd'"

	self assert: (KMShortcutPrinter createSymbolTable at: 'Shift') equals: (Character value: 16r21E7) asString.
	self deny: (KMShortcutPrinter createSymbolTable keys anySatisfy: [ :each | each isSymbol ])
]
