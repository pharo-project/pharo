"
I know the Unicode categories of the characters: whether a character is a letter, a digit, a separator, an uppercase letter and so on.
`Unicode` answers these questions. Most code sends messages to `Character` instead, such as `isLetter`.

`EncodedCharSet` is the superclass of the character sets that Pharo had in the past. `Unicode` is the only one left.
The conversion between characters and bytes, such as UTF-8, is in `Zinc-Character-Encoding-Core`.

## Interactions with other packages

*Used by*: `Kernel`, for the character set of `Character`, and `Text-Scanning`.
"
Class {
	#name : 'ManifestMultilingualEncodings',
	#superclass : 'PackageManifest',
	#category : 'Multilingual-Encodings-Manifest',
	#package : 'Multilingual-Encodings',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestMultilingualEncodings class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams' #'Collections-Abstract')
]
