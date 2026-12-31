"
I hold the texts: strings whose characters have attributes, such as a color, a font, an emphasis or an action to run on a click.
I describe a text. `Text-Scanning` measures and draws it.

## Entry points

- `Text` holds a string, and its attributes in a `RunArray`. Send `asText` to a string to get one.
- `TextAttribute` is the root of the attributes, such as `TextColor`, `TextEmphasis` and `TextAction`.
- `TextStream` builds a text piece by piece.
- `TextStyle` holds the fonts and the spacing used to show a text.

```smalltalk
'important' asText allBold
```

## Interactions with other packages

*Depends on*: `Colors`, and `Fonts-Abstract` for the fonts.

*Used by*: `Morphic-Widgets` for the text editors, `Shout` for the styling of code, `Microdown-RichTextComposer`, `Graphics-Fonts` and `Spec2-Adapters-Morphic`.

## Extension points

`TextAttribute` is subclassed to add an attribute. It takes effect in `emphasizeScanner:` when the text is drawn.
"
Class {
	#name : 'ManifestTextCore',
	#superclass : 'PackageManifest',
	#category : 'Text-Core-Manifest',
	#package : 'Text-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestTextCore class >> manuallyResolvedDependencies [

	^ #( #'AST-Core' )
]
