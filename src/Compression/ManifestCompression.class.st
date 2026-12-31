"
I compress and decompress data in the gzip, zlib and ZIP formats.

## Entry points

- `zipped` and `unzipped`, sent to a string or a byte array, use gzip.
- `GZipWriteStream` and `GZipReadStream` compress and decompress a stream. `ZLibWriteStream` and `ZLibReadStream` do the same for zlib.
- `ZipArchive` reads and writes a ZIP file. Each file or directory in it is a `ZipArchiveMember`.

```smalltalk
#[1 2 3] zipped unzipped
```

## Interactions with other packages

*Depends on*:
- `System-Hashing`, for the checksums.
- `FileSystem-Core`, to read and write archives on disk.
- `Zinc-Character-Encoding-Core`, for the names of the files in an archive.

*Used by*:
- `Monticello`: an `.mcz` file is a ZIP archive.
- `Zinc-HTTP`, for the compressed responses.
- `Graphics-Files`, for the image formats that use zlib.
- `FileSystem-Zip`, to use an archive as a file system.
"
Class {
	#name : 'ManifestCompression',
	#superclass : 'PackageManifest',
	#category : 'Compression-Manifest',
	#package : 'Compression',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestCompression class >> manuallyResolvedDependencies [
	^ #(#'Collections-Abstract')
]

{ #category : 'code-critics' }
ManifestCompression class >> ruleClassNameInSelectorRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'ZipArchive class' #isZipArchive: #true)) #'2020-04-30T09:18:38.202597+02:00') )
]
