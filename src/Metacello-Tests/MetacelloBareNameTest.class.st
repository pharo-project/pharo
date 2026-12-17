"
I test how Metacello's default resolver finds a project named without a repository, such as `TestToLock2` in `BaselineOfTestToLock1` or a root given by its name only. In order: the registry, then the repository of the baseline declaring it when that repository holds its baseline, then the Pharo version (`pharo://`).

The repositories are Tonel directories on a memory file system, given to a `MetacelloTestPlatform`; the test baselines are in the image, so nothing is fetched.
"
Class {
	#name : 'MetacelloBareNameTest',
	#superclass : 'MetacelloTestCase',
	#instVars : [
		'platform'
	],
	#category : 'Metacello-Tests-Resolution',
	#package : 'Metacello-Tests',
	#tag : 'Resolution'
}

{ #category : 'running' }
MetacelloBareNameTest >> lock2In: aResolution [

	^ aResolution projects detect: [ :each | each name = 'TestToLock2' ]
]

{ #category : 'private' }
MetacelloBareNameTest >> pharoVersion [
	"The Pharo version every script of these tests is given: never the image's own, on GitHub"

	^ 'tonel://pharo-version'
]

{ #category : 'private' }
MetacelloBareNameTest >> repository: aDescription holding: someProjectNames [
	"Give the platform, for aDescription, a Tonel directory holding the baselines of someProjectNames"

	platform repository: aDescription is: (self tonelRepositoryHolding: someProjectNames)
]

{ #category : 'running' }
MetacelloBareNameTest >> resolveLock1 [
	"TestToLock1, from http://repo.com, asks for TestToLock2 by its name only"

	^ Metacello new
		  baseline: 'TestToLock1';
		  repository: 'http://repo.com';
		  pharoVersion: self pharoVersion;
		  resolve
]

{ #category : 'running' }
MetacelloBareNameTest >> setUp [

	super setUp.
	platform := MetacelloTestPlatform new.
	MetacelloPlatform current: platform.
	self repository: self pharoVersion holding: #( 'TestToLock2' )
]

{ #category : 'tests' }
MetacelloBareNameTest >> testABareProjectNobodyHasIsAnError [

	| resolution |
	resolution := Metacello new
		              baseline: 'NoSuchProject';
		              pharoVersion: self pharoVersion;
		              resolve.

	self
		assert: (resolution errors collect: [ :each | each kind -> each text ]) asArray
		equals: { (#unknownProject -> 'Unknown project NoSuchProject: neither the registry nor the Pharo version have it') }
]

{ #category : 'tests' }
MetacelloBareNameTest >> testABareReferenceMissingFromTheDeclaringRepositoryTakesThePharoVersion [

	| lock2 |
	self repository: 'http://repo.com' holding: #( 'TestToLock1' ).

	lock2 := self lock2In: self resolveLock1.

	self assert: lock2 projectSpec repositoryDescriptions asArray equals: { MetacelloPharoVersion repositoryDescription }
]

{ #category : 'tests' }
MetacelloBareNameTest >> testABareReferenceNobodyHasIsAnError [
	"The error is about the project whose baseline names it"

	| resolution |
	self repository: 'http://repo.com' holding: #( 'TestToLock1' ).
	self repository: self pharoVersion holding: #(  ).

	resolution := self resolveLock1.

	self
		assert: (resolution errors collect: [ :each | each kind -> each text ]) asArray
		equals: { (#unknownProject -> 'Unknown project TestToLock2: neither the registry nor the Pharo version have it') }.
	self assert: (resolution subjectOf: resolution errors first) name equals: 'TestToLock1'
]

{ #category : 'tests' }
MetacelloBareNameTest >> testABareReferenceTakesItsSiblingFromTheDeclaringRepository [

	| lock2 |
	self repository: 'http://repo.com' holding: #( 'TestToLock1' 'TestToLock2' ).

	lock2 := self lock2In: self resolveLock1.

	self assert: lock2 projectSpec repositoryDescriptions asArray equals: #( 'http://repo.com' )
]

{ #category : 'tests' }
MetacelloBareNameTest >> testABareReferenceTakesTheRegisteredProject [

	| lock2 |
	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://registered.com';
		register.
	self repository: 'http://repo.com' holding: #( 'TestToLock1' 'TestToLock2' ).

	lock2 := self lock2In: self resolveLock1.

	self assert: lock2 projectSpec repositoryDescriptions asArray equals: #( 'http://registered.com' )
]

{ #category : 'tests' }
MetacelloBareNameTest >> testABareRootTakesThePharoVersion [

	| resolution |
	resolution := Metacello new
		              baseline: 'TestToLock2';
		              pharoVersion: self pharoVersion;
		              resolve.

	self
		assert: (self lock2In: resolution) projectSpec repositoryDescriptions asArray
		equals: { MetacelloPharoVersion repositoryDescription }
]

{ #category : 'tests' }
MetacelloBareNameTest >> testABareRootTakesTheRegisteredProject [

	| resolution |
	Metacello new
		baseline: 'TestToLock2';
		repository: 'http://registered.com';
		register.

	resolution := Metacello new
		              baseline: 'TestToLock2';
		              pharoVersion: self pharoVersion;
		              resolve.

	self assert: (self lock2In: resolution) projectSpec repositoryDescriptions asArray equals: #( 'http://registered.com' )
]

{ #category : 'tests' }
MetacelloBareNameTest >> testAProjectFromThePharoVersionIsRegisteredAsPharoVersion [
	"Even when the script gives a concrete Pharo version: a build path never reaches the registry"

	Metacello new
		baseline: 'TestToLock2';
		pharoVersion: self pharoVersion;
		loader: MetacelloTestLoader new;
		load.

	self
		assert: (MetacelloProjectRegistry
			 registrationNamed: 'BaselineOfTestToLock2'
			 ifPresent: [ :registration | registration repositoryDescriptions asArray ]
			 ifAbsent: [ #(  ) ])
		equals: { MetacelloPharoVersion repositoryDescription }
]
