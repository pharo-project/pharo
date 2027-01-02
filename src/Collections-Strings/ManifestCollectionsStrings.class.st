"
I hold the strings, the symbols and the sets of characters.

- `String` and `Symbol` are abstract. The real classes depend on the size of the characters: `ByteString` and `ByteSymbol` for codes up to 255, `WideString` and `WideSymbol` for the others. A string changes its class when it needs to.
- A symbol is a string that exists only once in the image, so two equal symbols are the same object.
- `CharacterSet`, `WideCharacterSet` and `CharacterSetComplement` answer quickly if they include a character. The first two start empty. The complement holds all characters except those excluded.

## Interactions with other packages

*Depends on*:
- `Collections-Sequenceable`: a string is an indexed collection of characters.
- `Collections-Weak`, for the table of the symbols.

*Used by*: almost every package.

I am part of the kernel that the bootstrap builds. The text with fonts and colors is in `Text-Core`, and the regular expressions are in `Regex-Core`.
"
Class {
	#name : 'ManifestCollectionsStrings',
	#superclass : 'PackageManifest',
	#category : 'Collections-Strings-Manifest',
	#package : 'Collections-Strings',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsStrings class >> packageName [
	^ #'Collections-Strings'
]
