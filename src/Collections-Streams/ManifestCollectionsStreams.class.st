"
I hold the streams over collections: `ReadStream`, `WriteStream` and `ReadWriteStream` read or write the elements of a collection one after the other.

Other streams have a special use:
- `Generator` turns a block that produces values into a stream.
- `LimitedWriteStream` stops when a maximum size is reached.
- `NullStream` ignores what is written to it.

The streams on files are in `Files`, and those that encode characters are in `Zinc-Character-Encoding-Core`.

## Interactions with other packages

*Used by*: the packages that read or write text or data, such as `AST-Core`, `Compression`, `Microdown` and `Regex-Core`.

I am part of the kernel that the bootstrap builds.

## Extension points

`DecoratorStream` is subclassed to wrap a stream and change some of its messages. `CodeImport` and `CodeExport` do it.
"
Class {
	#name : 'ManifestCollectionsStreams',
	#superclass : 'PackageManifest',
	#category : 'Collections-Streams-Manifest',
	#package : 'Collections-Streams',
	#tag : 'Manifest'
}

{ #category : 'meta data' }
ManifestCollectionsStreams class >> dependencies [
	^ #(#'Collections-Strings' #'Collections-Support' #'Collections-Sequenceable' #Kernel #'Collections-Native')
]

{ #category : 'meta data' }
ManifestCollectionsStreams class >> packageName [
	^ #'Collections-Streams'
]
