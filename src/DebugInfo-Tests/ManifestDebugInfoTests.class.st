"
I hold the tests of `DebugInfo`, run on both the online and the offline information, and those of `InstructionClient`, a class of `System-Interpreter`.
"
Class {
	#name : 'ManifestDebugInfoTests',
	#superclass : 'PackageManifest',
	#category : 'DebugInfo-Tests-Manifest',
	#package : 'DebugInfo-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestDebugInfoTests class >> ruleUseSetUpRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGPackageDefinition #(#'DebugInfo-Tests')) #'2025-09-10T14:10:08.434728+02:00') )
]
