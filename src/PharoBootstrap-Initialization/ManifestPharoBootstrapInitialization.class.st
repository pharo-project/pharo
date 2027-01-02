"
I finish the work of the bootstrap from inside the new image, at its first start: I initialize the base classes, the transcript and the errors, then restore the protocols and the extension methods that the bootstrap could not set.
`PharoBootstrapInitialization` does everything, on its class side. The scripts of the bootstrap call it, and nothing uses me afterwards.

## Interactions with other packages

*Used by*: `PharoBootstrap`, which runs in the host image and builds the image that contains me, and the scripts in `bootstrap/scripts`.

*Must not depend on*: any package loaded after the kernel that the bootstrap builds. I run before them.
"
Class {
	#name : 'ManifestPharoBootstrapInitialization',
	#superclass : 'PackageManifest',
	#category : 'PharoBootstrap-Initialization-Manifest',
	#package : 'PharoBootstrap-Initialization',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestPharoBootstrapInitialization class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Collections-Abstract' #'Collections-Sequenceable')
]

{ #category : 'meta-data - dependency analyser' }
ManifestPharoBootstrapInitialization class >> packageName [
	^ #'PharoBootstrap-Initialization'
]
