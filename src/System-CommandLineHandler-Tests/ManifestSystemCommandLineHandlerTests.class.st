"
I hold the tests of `System-CommandLineHandler`, and those of the command `perform` of `Clap-Commands-Pharo`.
"
Class {
	#name : 'ManifestSystemCommandLineHandlerTests',
	#superclass : 'PackageManifest',
	#category : 'System-CommandLineHandler-Tests-Manifest',
	#package : 'System-CommandLineHandler-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestSystemCommandLineHandlerTests class >> ruleRBBadMessageRuleV1FalsePositive [
	^ #(#(#(#RGClassDefinition #(#STCommandLineHandlerTest)) #'2019-06-30T23:16:50.788113+02:00') )
]
