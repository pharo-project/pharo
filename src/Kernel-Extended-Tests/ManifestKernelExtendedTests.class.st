"
I hold the tests of `Kernel` and `Kernel-CodeModel` that need more than the first image of the bootstrap: the compiler, the traits of `Kernel-Traits` or `Deprecation`. I also hold the tests of `Deprecation` and of the character sets of `Multilingual-Encodings`.
I use example classes of `Kernel-Tests`, such as `PoolDefiner`, so it must be loaded before me.
"
Class {
	#name : 'ManifestKernelExtendedTests',
	#superclass : 'PackageManifest',
	#category : 'Kernel-Extended-Tests-Manifest',
	#package : 'Kernel-Extended-Tests',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestKernelExtendedTests class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'Transcript-NonInteractive' #'Math-Operations-Extensions')
]
