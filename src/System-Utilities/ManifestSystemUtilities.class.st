"
I hold two objects without another home:

- `Clipboard` is the clipboard of the image. `OSWindow-Core` replaces it by the one of the operating system.
- `Continuation` saves the execution of a process, to resume it later.
"
Class {
	#name : 'ManifestSystemUtilities',
	#superclass : 'PackageManifest',
	#category : 'System-Utilities-Manifest',
	#package : 'System-Utilities',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSystemUtilities class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Kernel-CodeModel' #'Text-Core' #'Collections-Abstract')
]
