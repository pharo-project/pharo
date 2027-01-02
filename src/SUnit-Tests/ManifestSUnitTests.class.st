"
I hold the tests of `SUnit-Core`.
Some of my test classes only serve as data for the others, such as those that fail on purpose.
`Debugging-Utils-Tests` subclasses my tests of the execution environment, to run them with a halt.
"
Class {
	#name : 'ManifestSUnitTests',
	#superclass : 'PackageManifest',
	#category : 'SUnit-Tests-Manifest',
	#package : 'SUnit-Tests',
	#tag : 'Manifest'
}
