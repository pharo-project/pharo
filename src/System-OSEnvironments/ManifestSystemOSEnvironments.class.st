"
I give access to the environment variables of the operating system.

## Entry points

`OSEnvironment current` behaves like a dictionary, on all the platforms.

```smalltalk
OSEnvironment current at: 'HOME' ifAbsent: [ nil ]
```

## Interactions with other packages

*Depends on*: `UnifiedFFI`, to call libc and Windows.

*Used by*: `OSWindow-Core` and `Morphic-Initialization`.
"
Class {
	#name : 'ManifestSystemOSEnvironments',
	#superclass : 'PackageManifest',
	#category : 'System-OSEnvironments-Manifest',
	#package : 'System-OSEnvironments',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemOSEnvironments class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Character-Encoding-Core')
]
