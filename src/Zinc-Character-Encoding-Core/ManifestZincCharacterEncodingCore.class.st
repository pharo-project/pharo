"
I convert characters to bytes and bytes to characters, for strings and for streams: UTF-8, UTF-16, UTF-32, the encodings of one byte, Base64 and the percent encoding of the URLs.
I come from Zinc, but have nothing to do with HTTP: the files and the sources of Pharo are read through me.

## Entry points

```smalltalk
'élève' utf8Encoded utf8Decoded
```

- `utf8Encoded`, `encodeWith:`, `utf8Decoded` and `decodeWith:` convert strings and byte arrays.
- `ZnCharacterEncoder` is the superclass of the encodings. An invalid input signals a `ZnCharacterEncodingError`: nothing is ignored in silence.
- `ZnCharacterReadStream` and `ZnCharacterWriteStream` read and write characters over a binary stream.
- `ZnBufferedReadStream` and `ZnBufferedWriteStream` add a buffer to a stream. Send `flush` or `close` to the second one, otherwise the end is not written.
- `ZnNewLineWriterStream` writes the line endings of a chosen convention.

## Interactions with other packages

*Used by*: many packages, among them `FileSystem-Core`, `Compression`, `Clap-Core`, `Zinc-Resource-Meta-Core` and `Zinc-HTTP`.

*Must not depend on*: `Zinc-HTTP`. I am part of the first image of the bootstrap, where there is no network. What needs it is an extension in `Zinc-HTTP`, such as the creation of an encoding from a specification on the web.
"
Class {
	#name : 'ManifestZincCharacterEncodingCore',
	#superclass : 'PackageManifest',
	#category : 'Zinc-Character-Encoding-Core-Manifest',
	#package : 'Zinc-Character-Encoding-Core',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestZincCharacterEncodingCore class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Resource-Meta-Core')
]
