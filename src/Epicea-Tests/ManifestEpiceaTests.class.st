"
I hold the tests of `Epicea`.
The integration tests use their own `EpMonitor`, and create and remove classes in the image.
`NewTools-Epicea-Tests` uses my helpers.
"
Class {
	#name : 'ManifestEpiceaTests',
	#superclass : 'PackageManifest',
	#category : 'Epicea-Tests-Manifest',
	#package : 'Epicea-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestEpiceaTests class >> ruleEmptyExceptionHandlerRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#EpDisabledIntegrationTest #testDisableDuringWithInterruption #false)) #'2021-11-27T00:09:09.223669+01:00') )
]
