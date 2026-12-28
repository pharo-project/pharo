Class {
	#name : 'ClyTextEditorTest',
	#superclass : 'TestCase',
	#category : 'Calypso-SystemTools-QueryBrowser-Tests-Tests',
	#package : 'Calypso-SystemTools-QueryBrowser-Tests',
	#tag : 'Tests'
}

{ #category : 'tests' }
ClyTextEditorTest >> testClassNamesContainingItSearchesTheClassNames [

	| editor navigation textArea |
	navigation := MockObject new.
	navigation on: #browseClassesWithNamesContaining:caseSensitive: withArguments: {
			'OrderedColl'.
			MockObject any }.
	textArea := RubEditingArea new.
	textArea setTextWith: 'OrderedColl'.
	textArea model: (ClyTextModelStub new systemNavigation: navigation).
	editor := ClyTextEditor forTextArea: textArea.
	editor selectAll.

	editor classNamesContainingIt.

	self verify: navigation
]
