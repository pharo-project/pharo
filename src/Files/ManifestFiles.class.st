"
I give the basic access to files: the primitives of the virtual machine, binary streams on files, and the standard input, output and error streams.
Most code should use `FileSystem-Core` and `FileSystem-Disk` instead, which are built over me.

## Entry points

- `File` holds the primitives, and represents an open file or a path on the disk.
- `BinaryFileStream` is the stream on a file. It has no buffer and does not convert characters.
- `Stdio stdin`, `Stdio stdout` and `Stdio stderr` are the standard streams.

## Interactions with other packages

*Depends on*:
- `System-Platforms`, for what depends on the operating system.
- `Zinc-Character-Encoding-Core`, to encode the names of the files.
- `System-Finalization`, to close the files that nobody uses any more.

*Used by*: `FileSystem-Core` and `FileSystem-Disk`, and the packages that run before them, such as `Transcript-NonInteractive`.

*Must not depend on*: the `FileSystem-*` packages. I am part of the kernel that the bootstrap builds, and they are loaded later.
"
Class {
	#name : 'ManifestFiles',
	#superclass : 'PackageManifest',
	#category : 'Files-Manifest',
	#package : 'Files',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestFiles class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Kernel-CodeModel' #'Collections-Abstract' #'System-Support')
]

{ #category : 'code-critics' }
ManifestFiles class >> ruleRBClassNameInSelectorRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#'File class' #deleteFile: #true)) #'2018-05-14T09:42:47.857795-07:00') )
]
