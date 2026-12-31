"
I hold the critique rules about tests: the name of test classes and of their package, `super setUp` and `super tearDown` at the right place, `assert:equals:` instead of `assert:` with `=`.
I also hold the rule on `super initialize`, which is about all classes.

*Depends on*: `Renraku`, the framework of the rules.
"
Class {
	#name : 'ManifestSUnitRules',
	#superclass : 'PackageManifest',
	#category : 'SUnit-Rules-Manifest',
	#package : 'SUnit-Rules',
	#tag : 'Manifest'
}
