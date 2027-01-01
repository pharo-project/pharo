"
I am a Metacello loader for tests: I neither fetch repositories nor load code, I only remember which packages were asked to load and from where, and the packages whose postLoad told me that it ran.
"
Class {
	#name : 'MetacelloTestLoader',
	#superclass : 'MetacelloMonticelloLoader',
	#instVars : [
		'loaded',
		'postLoaded'
	],
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'loading' }
MetacelloTestLoader >> fetchPackageDirective: aPackageLoadDirective [
	"Nothing to fetch"

	
]

{ #category : 'initialization' }
MetacelloTestLoader >> initialize [

	super initialize.
	loaded := OrderedCollection new.
	postLoaded := OrderedCollection new
]

{ #category : 'loading' }
MetacelloTestLoader >> loadAtomicPackageDirectives: packageDirectives engine: anEngine [

	packageDirectives do: [ :each |
		loaded add: each spec name -> (each repositorySpecs collect: [ :spec | spec description ] as: Array) ]
]

{ #category : 'loading' }
MetacelloTestLoader >> loaded [
	"Package name -> repository descriptions, in the order they were asked to load"

	^ loaded
]

{ #category : 'loading' }
MetacelloTestLoader >> postLoaded [
	"The names of the packages whose postLoad ran, in order"

	^ postLoaded
]

{ #category : 'loading' }
MetacelloTestLoader >> postLoaded: aPackageName [

	postLoaded add: aPackageName
]

{ #category : 'loading' }
MetacelloTestLoader >> resolveRepositorySpecs: aCollection [

	^ aCollection
]
