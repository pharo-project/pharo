"
I call C functions from Pharo, and let C call Pharo back.

## Entry points

- `ffiCall:` is sent in a method with the C signature of the function. The first time the method runs, I generate the bytecode of the call and replace the method by it.
- `FFILibrary` represents a C library and finds its file on each platform. `LibC` is a simple example to read.
- `FFIStructure`, `FFIUnion`, `FFIEnumeration` and `FFIOpaqueObject` are subclassed to describe the C types of a library.
- `FFICallback` gives a block to C as a function.
- `FFIExternalResourceManager` frees external resources when their Pharo object is garbage collected.

## Interactions with other packages

*Depends on*:
- `FFI-Kernel`, for the addresses and the external memory.
- `OpalCompiler-Core`, to generate the bytecode of the calls.

*Used by*: the bindings to C libraries, such as `LibGit-Core`, `Athens-Cairo`, `FreeType` and `OSWindow-SDL2`, and `System-OSEnvironments`, `WebBrowser-Core` and `Native-Browser` for calls to the system.

## Extension points

`TFRunner` says in which thread the calls run: the one of the virtual machine with `TFSameThreadRunner`, or another one with `TFWorker`, which lets Pharo run during a long call.

## Platform and loading

- The classes whose name starts with `TF` need the ThreadedFFI plugin of the virtual machine.
- The generated methods depend on the platform and on the libraries found. `FFIMethodRegistry` knows them, and resets them when the image starts.
- The tag `Deprecated` holds the old names of some types, such as `FFIExternalStructure` for `FFIStructure`.
"
Class {
	#name : 'ManifestUnifiedFFI',
	#superclass : 'PackageManifest',
	#category : 'UnifiedFFI-Manifest',
	#package : 'UnifiedFFI',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestUnifiedFFI class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Zinc-Character-Encoding-Core' #'Transcript-NonInteractive')
]
