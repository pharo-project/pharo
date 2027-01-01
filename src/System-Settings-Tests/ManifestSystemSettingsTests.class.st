"
I hold the tests of `System-Settings-Core`. `MockSettings` declares the settings that they use.
"
Class {
	#name : 'ManifestSystemSettingsTests',
	#superclass : 'PackageManifest',
	#category : 'System-Settings-Tests-Manifest',
	#package : 'System-Settings-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestSystemSettingsTests class >> ruleConsistencyCheckRuleV1FalsePositive [

	<ignoreForCoverage>
	^ #(#(#(#RGMethodDefinition #(#SystemSettingsPersistenceTest #testStoreSettingNodes #false)) #'2023-02-28T10:40:51.861355+01:00') )
]
