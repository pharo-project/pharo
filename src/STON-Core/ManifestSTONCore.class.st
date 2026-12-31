"
I read and write objects in STON (Smalltalk Object Notation), a text format that people can read. It looks like JSON, with the class of the objects, symbols, and references between objects. I also read and write JSON.

## Entry points

- `STON` is the facade: `toString:`, `toStringPretty:` and `fromString:`, and the same with streams.
- `STONJSON` is the facade for JSON. It only writes lists, dictionaries and simple values.
- `STONWriter` and `STONReader` hold the options.

```smalltalk
STON fromString: (STON toString: { 1/2. #symbol. 3@4 })
```

For a binary and faster format, which also serializes code, see `Fuel-Core`.

## Interactions with other packages

*Depends on*: `Kernel`, the collections, `System-Time` and `FileSystem-Core`, for the objects that have their own notation.

*Used by*:
- `MonticelloTonel-Core` and `MonticelloFileTree-Core`, for the metadata of the source files.
- `System-Settings-Core`, to store the settings.
- `Ombu`, for the files of code changes.

The support of the classes of other packages, such as colors, texts and URLs, is in `STON-Extensions`. I load without them.

## Extension points

- `stonOn:` and, on the class side, `fromSton:` define the notation of a class.
- `stonName`, on the class side, changes the name written for the class.
- `stonAllInstVarNames`, on the class side, chooses the variables to write.
"
Class {
	#name : 'ManifestSTONCore',
	#superclass : 'PackageManifest',
	#category : 'STON-Core-Manifest',
	#package : 'STON-Core',
	#tag : 'Manifest'
}
