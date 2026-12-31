"
I hold the objects that represent memory outside Pharo: addresses, C structures and unions, and the types of their data.
I do not call C functions: `UnifiedFFI` does it, over me.

## Entry points

- `ExternalAddress` is a pointer. It also allocates and frees external memory.
- `ExternalStructure` and `ExternalUnion` are the superclasses of the structures and unions of `UnifiedFFI`.
- `Win32WideString` converts the strings given to Windows.

## Interactions with other packages

*Used by*: `UnifiedFFI` first, then the bindings to C libraries: `LibGit-Core`, `OSWindow-SDL2`, `FreeType` and `Athens-Cairo`.

*Must not depend on*: `UnifiedFFI`. I am loaded without it, during the bootstrap.

## Extension points

`FFIBackend` is subclassed to say how the memory is allocated and the symbols are found. The available subclass with the highest priority is used, `TFFIBackend` of `UnifiedFFI` in a normal image. Without any, `NullFFIBackend` is used.
"
Class {
	#name : 'ManifestFFIKernel',
	#superclass : 'PackageManifest',
	#category : 'FFI-Kernel-Manifest',
	#package : 'FFI-Kernel',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFFIKernel class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Character-Encoding-Core' #'Transcript-NonInteractive' #'Collections-Abstract' #'System-Support')
]
