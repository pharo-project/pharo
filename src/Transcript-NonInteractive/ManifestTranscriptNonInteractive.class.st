"
I hold the transcript used when there is no user interface: it writes on the standard output, on the standard error, or in a file.
I also add to every object the messages to write on the transcript, such as `traceNewLine:`.

`NonInteractiveTranscript stdout install` replaces the transcript of the image.

## Interactions with other packages

*Depends on*: `Files`, for the standard streams and the files.

*Used by*: `PharoBootstrap-Initialization`, which installs me in the new image, `UIManager` for the images without user interface, and `Tool-Base`, which writes one file each day.

*Must not depend on*: any user interface. I am part of the kernel that the bootstrap builds.
"
Class {
	#name : 'ManifestTranscriptNonInteractive',
	#superclass : 'PackageManifest',
	#category : 'Transcript-NonInteractive-Manifest',
	#package : 'Transcript-NonInteractive',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestTranscriptNonInteractive class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Kernel-CodeModel' #'Transcript-NonInteractive' #'System-Support')
]
