"
I hold the tests of `Zodiac-Core`.
Some tests of the encrypted connections need the network and the SSL plugin: `ZdcSecureSocketStreamTest` and `ZdcPluginSSLSessionFinalizationTest` connect to real sites.
"
Class {
	#name : 'ManifestZodiacTests',
	#superclass : 'PackageManifest',
	#category : 'Zodiac-Tests-Manifest',
	#package : 'Zodiac-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestZodiacTests class >> ruleEmptyExceptionHandlerRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#ZdcPluginSSLSessionFinalizationTest #tearDown #false)) #'2025-07-28T11:33:08.113066+02:00') )
]

{ #category : 'code-critics' }
ManifestZodiacTests class >> ruleReClassNotCategorizedRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGPackageDefinition #(#'Zodiac-Tests')) #'2025-07-28T11:33:19.100601+02:00') )
]
