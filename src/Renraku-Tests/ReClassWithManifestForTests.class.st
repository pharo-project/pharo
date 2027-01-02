"
I am an example class for SmalllintManifestCheckerTest. ManifestRenrakuTests says that one of my methods is a false positive of ReAllMethodsRuleForTests, and that another one is a TODO.
"
Class {
	#name : 'ReClassWithManifestForTests',
	#superclass : 'Object',
	#category : 'Renraku-Tests-Rules',
	#package : 'Renraku-Tests',
	#tag : 'Rules'
}

{ #category : 'examples' }
ReClassWithManifestForTests >> falsePositiveMethod [

	^ self
]

{ #category : 'examples' }
ReClassWithManifestForTests >> toDoMethod [

	^ self
]

{ #category : 'examples' }
ReClassWithManifestForTests >> unknownMethod [

	^ self
]
