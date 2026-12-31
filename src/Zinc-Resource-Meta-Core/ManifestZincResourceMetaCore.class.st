"
I describe resources without reading them: where they are, with `ZnUrl`, and in which format, with `ZnMimeType`.

## Entry points

```smalltalk
'https://pharo.org/web/download?version=15' asZnUrl queryAt: 'version'
```

- `asZnUrl` converts a string or a file reference, and `asZnMimeType` a string.
- `mimeTypes`, sent to a file reference, guesses the format of a file.
- `ZnOptions` holds the options of Zinc, such as the timeouts. They can be changed for one process.
- `ZnMultiValueDictionary` is a dictionary where a key can have several values, as in the query of a URL.

## Interactions with other packages

*Depends on*: `Zinc-Character-Encoding-Core`, for the percent encoding of the URLs.

*Used by*: `Zinc-HTTP`, and packages that need URLs or MIME types without HTTP, such as `Network-Mail` and `STON-Extensions`.

*Must not depend on*: `Zinc-HTTP`. What downloads a URL, such as `retrieveContents`, is an extension there.

## Extension points

`ZnUrlOperation` is subclassed to add an operation on the URLs of some schemes. `ZnUrl` finds the subclass from the name of the operation and the scheme.
"
Class {
	#name : 'ManifestZincResourceMetaCore',
	#superclass : 'PackageManifest',
	#category : 'Zinc-Resource-Meta-Core-Manifest',
	#package : 'Zinc-Resource-Meta-Core',
	#tag : 'Manifest'
}
