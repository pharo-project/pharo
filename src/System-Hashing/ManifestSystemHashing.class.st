"
I compute hashes and checksums of bytes: MD5, SHA-1, SHA-256, CRC and Adler-32. I also hold HMAC and the DSA signatures.

```smalltalk
(SHA256 hashMessage: 'Pharo') hex
```

## Entry points

`HashFunction` is the root of the hash functions: send `hashMessage:` or `hashStream:` to one of its subclasses. `Checksum` is the root of the checksums.

## Interactions with other packages

*Used by*: `Compression`, `Fuel-Core` and Iceberg.

I am not the source of `Object>>#hash`, which is in the kernel. MD5 and SHA-1 are no longer safe against attacks: I keep them for the formats and the protocols that need them.
"
Class {
	#name : 'ManifestSystemHashing',
	#superclass : 'PackageManifest',
	#category : 'System-Hashing-Manifest',
	#package : 'System-Hashing',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemHashing class >> manuallyResolvedDependencies [
	^ #(#'Collections-Streams' #'System-Platforms' #'Collections-Abstract')
]
