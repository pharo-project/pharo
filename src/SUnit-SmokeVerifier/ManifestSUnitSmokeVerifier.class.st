"
I hold tests that a project subclasses to run all its examples: each class-side method with the pragma `<script>` or `<example>` must run without error, and each `<sampleInstance>` method must answer an instance of its class.

## Entry points

Subclass `SmokeScriptMethodsShouldNotBreakTest` or `SmokeSampleInstanceMethodsReturnInstanceTest` in the tests of the project, and override `packageNamesToCheck` on the class side. By default no package is checked, and the test fails.

## Interactions with other packages

*Depends on*: `SUnit-Core` only, so that any project can load me.

*Must not depend on*: any user interface. A project whose scripts open windows overrides `runMethod` to close them.
"
Class {
	#name : 'ManifestSUnitSmokeVerifier',
	#superclass : 'PackageManifest',
	#category : 'SUnit-SmokeVerifier-Manifest',
	#package : 'SUnit-SmokeVerifier',
	#tag : 'Manifest'
}
