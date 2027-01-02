"
I measure and draw the texts of `Text-Core`: where the lines break, where each character is, and how it is drawn on a form.

Each task has its scanner, a subclass of `CharacterScanner`:
- `CompositionScanner` breaks the text into lines, each one a `TextLine`. `TextComposer` uses it to compose a whole text.
- `CharacterBlockScanner` finds the character at a point, or the place of a character.
- `BitBltDisplayScanner` draws the text.

## Interactions with other packages

*Depends on*: `Text-Core`. I extend its attributes with `emphasizeScanner:`, the message that applies them to a scanner.

*Used by*: `Morphic-Widgets`, for its paragraphs.

## Extension points

`DisplayScanner` is subclassed to draw with another library. `Athens-Morphic` does it.
"
Class {
	#name : 'ManifestTextScanning',
	#superclass : 'PackageManifest',
	#category : 'Text-Scanning-Manifest',
	#package : 'Text-Scanning',
	#tag : 'Manifest'
}
