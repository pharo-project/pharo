"
I hold the tests of `UndefinedClasses`. They use `ClassParser` to read class definitions.
"
Class {
	#name : 'ManifestUndefinedClassesTests',
	#superclass : 'PackageManifest',
	#category : 'UndefinedClasses-Tests-Manifest',
	#package : 'UndefinedClasses-Tests',
	#tag : 'Manifest'
}

{ #category : 'code-critics' }
ManifestUndefinedClassesTests class >> ruleUtilityMethodsRuleV1FalsePositive [
	^ #(#(#(#RGMethodDefinition #(#UndefinedClassTest #createClassFromDefinitionString: #false)) #'2021-11-17T07:23:16.420579+01:00') )
]
