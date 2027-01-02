"
I hold the tests of `Beacon-Core`.
"
Class {
	#name : 'ManifestBeaconCoreTests',
	#superclass : 'PackageManifest',
	#category : 'Beacon-Core-Tests-Manifest',
	#package : 'Beacon-Core-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestBeaconCoreTests class >> ruleRBBadMessageRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#WrapperSignalTest #testAsBeaconSignalTransformsIntoWrapperSignal #false)) #'2019-09-16T11:41:03.590505+02:00') )
]
