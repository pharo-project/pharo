"
I am the superclass of Metacello's tests: each test runs with a registry of its own, empty, and a `MetacelloTestPlatform` (the one Iceberg installs clones the repositories it is asked for); both are put back afterwards, even when the test fails. Nothing a test registers or loads reaches the image's registry.

The repository of the test baselines, http://repo.com, is a Tonel directory on a memory file system holding `BaselineOfTestToLock2`: `BaselineOfTestToLock1` asks for it by its name only, and finds it there without the network.
"
Class {
	#name : 'MetacelloTestCase',
	#superclass : 'TestCase',
	#instVars : [
		'previousRegistry',
		'previousPlatform'
	],
	#category : 'Metacello-Tests',
	#package : 'Metacello-Tests'
}

{ #category : 'helpers' }
MetacelloTestCase >> registryInstalling: someProjectSpecs [
	"A registry where the image has each of someProjectSpecs installed, loaded from its repository"

	^ self registryInstalling: someProjectSpecs locking: #(  )
]

{ #category : 'helpers' }
MetacelloTestCase >> registryInstalling: someProjectSpecs locking: someProjectNames [
	"A registry where the image has each of someProjectSpecs installed, loaded from its repository, and the projects named someProjectNames locked"

	| registry |
	registry := MetacelloProjectRegistry new.
	someProjectSpecs do: [ :each |
		registry registerProjectRegistration: ((MetacelloProjectRegistration projectSpec: each)
			 loadedInImage: true;
			 locked: (someProjectNames includes: each name);
			 yourself) ].
	^ registry
]

{ #category : 'running' }
MetacelloTestCase >> setUp [

	super setUp.
	previousRegistry := MetacelloProjectRegistry registry.
	previousPlatform := MetacelloPlatform current.
	MetacelloProjectRegistry registry: MetacelloProjectRegistry new.
	MetacelloPlatform current: (MetacelloTestPlatform new
		 repository: 'http://repo.com' is: (self tonelRepositoryHolding: #( 'TestToLock2' ));
		 yourself)
]

{ #category : 'running' }
MetacelloTestCase >> tearDown [

	MetacelloPlatform current: previousPlatform.
	MetacelloProjectRegistry registry: previousRegistry.
	super tearDown
]

{ #category : 'private' }
MetacelloTestCase >> tonelRepositoryHolding: someProjectNames [
	"A Tonel directory on a memory file system holding the baselines of someProjectNames, as packages only"

	| directory |
	directory := FileSystem memory / 'src'.
	directory ensureCreateDirectory.
	someProjectNames do: [ :each |
		| package |
		package := (directory / ('BaselineOf' , each)) ensureCreateDirectory.
		package / 'package.st' writeStreamDo: [ :stream | stream nextPutAll: 'Package { #name : #BaselineOf' , each , ' }' ] ].
	^ TonelRepository new
		  directory: directory;
		  yourself
]
