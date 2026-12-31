"
I hold the tests of `Metacello-Core`. They need no network: their repositories are in memory.
The classes whose name starts with `BaselineOfTest` are the projects that the tests load. They are no real projects.
`MetacelloTestCase` is the superclass to use for tests that load or register projects: it gives each test an empty registry and puts the one of the image back. `Metacello-MVS-Tests` uses it too.
"
Class {
	#name : 'ManifestMetacelloTests',
	#superclass : 'PackageManifest',
	#category : 'Metacello-Tests-Manifest',
	#package : 'Metacello-Tests',
	#tag : 'Manifest'
}
