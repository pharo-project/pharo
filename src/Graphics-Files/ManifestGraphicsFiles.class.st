"
I read and write images in files or streams: BMP, GIF, JPEG and PNG.

```smalltalk
PNGReadWriter putForm: (Form extent: 10 @ 10 depth: 32) onFileNamed: 'picture.png'.
ImageReadWriter formFromFileNamed: 'picture.png'
```

`ImageReadWriter` finds the format from the first bytes of the stream. I also add `Form class>>#fromFileNamed:`.

## Interactions with other packages

*Depends on*:
- `Graphics-Display Objects` and `Graphics-Primitives`, for the forms.
- `Compression`, for the content of the PNG files.

*Used by*: `Microdown`, `Morphic-Widgets`, `Morphic-Desktop`, `System-FileRegistry` and `Zinc-HTTP-Graphics`.

## Extension points

`ImageReadWriter` is subclassed to support another format. A subclass answers `understandsImageFormat:`, and is found without registration.
"
Class {
	#name : 'ManifestGraphicsFiles',
	#superclass : 'PackageManifest',
	#category : 'Graphics-Files-Manifest',
	#package : 'Graphics-Files',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestGraphicsFiles class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive')
]
