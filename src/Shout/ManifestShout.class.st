"
I colour Pharo code: I walk through its syntax tree and give each part of the text a colour and a style.

## Entry points

- `SHRBTextStyler` styles a text.
- `SHPreferences` holds the settings: colours on or off, and which style table to use.

## Interactions with other packages

*Depends on*: `AST-Core` for the tree, and `Text-Core` for the attributes of the text.

*Used by*: `Rubric-Styling` for the text editors, `Spec2-Code-Morphic`, `Microdown-RichTextComposer` for the code in comments, and `NECompletion-Morphic` for the colours of the menu.

## Extension points

- A class-side method of `SHRBTextStyler` with the pragma `<styleTable: 'My style'>` adds a style, which the settings then propose. The class comment explains the format of a table.
- `styleNameIn:`, sent to a variable, answers the name of its style. A new kind of variable redefines it.
"
Class {
	#name : 'ManifestShout',
	#superclass : 'PackageManifest',
	#category : 'Shout-Manifest',
	#package : 'Shout',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestShout class >> ruleRBBadMessageRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#SHRBTextStyler #unstyledTextFrom: #false)) #'2019-07-11T10:39:24.675084+02:00') )
]
