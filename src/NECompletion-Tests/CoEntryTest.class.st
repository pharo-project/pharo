"
I test the completion entries.
"
Class {
	#name : 'CoEntryTest',
	#superclass : 'TestCase',
	#category : 'NECompletion-Tests',
	#package : 'NECompletion-Tests'
}

{ #category : 'tests' }
CoEntryTest >> testHighlightNamesAreShoutStyleNames [
	"The completion menu styles an entry with the Shout style named by the entry"

	{ CoInstVarEntry. CoClassVarEntry. CoGlobalEntry } do: [ :each |
		| name |
		name := (each contents: 'a' node: nil) hightlightSymbol.
		self deny: name isSymbol.
		self assert: (NECMenuMorph convertToSHSymbol: name) equals: name ]
]

{ #category : 'tests' }
CoEntryTest >> testUnknownHighlightNameFallsBackToTheDefaultStyle [

	| name |
	name := NECMenuMorph convertToSHSymbol: 'notAStyleName'.
	self deny: name isSymbol.
	self assert: name equals: 'default'
]
