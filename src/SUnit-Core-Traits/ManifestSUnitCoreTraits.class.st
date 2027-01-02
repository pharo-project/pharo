"
I hold `TAssertable`, a trait that gives the assertions of SUnit to classes that are not tests.
`TestCase` does not use it: its assertions come from `TestAsserter`, in `SUnit-Core`. In this repository, only tests of the refactorings and of Ring refer to the trait, as an example of a trait. Do not build on me.
"
Class {
	#name : 'ManifestSUnitCoreTraits',
	#superclass : 'PackageManifest',
	#category : 'SUnit-Core-Traits-Manifest',
	#package : 'SUnit-Core-Traits',
	#tag : 'Manifest'
}

{ #category : 'meta-data - dependency analyser' }
ManifestSUnitCoreTraits class >> manuallyResolvedDependencies [

	<ignoreForCoverage>
	^ #(#'System-Time')
]
