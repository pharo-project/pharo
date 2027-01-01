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

	| baselines |
	super setUp.
	previousRegistry := MetacelloProjectRegistry registry.
	previousPlatform := MetacelloPlatform current.
	MetacelloProjectRegistry registry: MetacelloProjectRegistry new.
	MetacelloPlatform current: MetacelloTestPlatform new.
	"Each repository the tests and their baselines name holds every test baseline"
	baselines := self tonelRepositoryHolding: self testBaselineNames.
	#( 'http://repo.com' 'http://dev.com' 'http://registered.com' 'http://left.com' 'http://right.com' 'http://v1.com' 'http://v2.com' ) do: [ :each |
		MetacelloPlatform current repository: each is: baselines ]
]

{ #category : 'running' }
MetacelloTestCase >> tearDown [

	MetacelloPlatform current: previousPlatform.
	MetacelloProjectRegistry registry: previousRegistry.
	super tearDown
]

{ #category : 'helpers' }
MetacelloTestCase >> testBaselineNames [
	"The projects of the BaselineOf classes of these tests, which http://repo.com holds"

	^ #( 'TestToLock1' 'TestToLock2' 'TestCycleA' 'TestCycleB' 'TestCycleRoot' 'TestDiamond' 'TestDiamondLeft' 'TestDiamondRight' 'TestGroups' 'TestGroupsLate'
	     'TestGroupsShared' 'TestNoHooks' 'TestNoHooksLate' 'TestNoHooksShared' 'TestAtomic' 'TestAtomicGroups' 'TestAtomicGroupsLate' 'TestAtomicGroupsShared' 'TestPattern' )
]

{ #category : 'helpers' }
MetacelloTestCase >> tonelRepositoryHolding: someProjectNames [
	"A Tonel directory on a memory file system holding the baselines of someProjectNames: the BaselineOf classes of these tests, written as Tonel. The resolvers read baselines from the repository, never from the image"

	| directory |
	directory := FileSystem memory / 'src'.
	directory ensureCreateDirectory.
	someProjectNames do: [ :each |
		| name package |
		name := 'BaselineOf' , each.
		package := (directory / name) ensureCreateDirectory.
		package / 'package.st' writeStreamDo: [ :stream | stream nextPutAll: 'Package { #name : #' , name , ' }' ].
		package / (name , '.class.st') writeStreamDo: [ :stream | self writeTonelOf: (self class environment at: name asSymbol) on: stream ] ].
	^ TonelRepository new
		  directory: directory;
		  yourself
]

{ #category : 'helpers' }
MetacelloTestCase >> writeTonelOf: aBaselineClass on: aStream [
	"Write aBaselineClass, a subclass of BaselineOf without variables, in Tonel, in a package of its own name"

	aStream
		nextPutAll: 'Class {'; lf;
		nextPutAll: '	#name : #' , aBaselineClass name , ','; lf;
		nextPutAll: '	#superclass : #' , aBaselineClass superclass name , ','; lf;
		nextPutAll: '	#category : #' , aBaselineClass name; lf;
		nextPutAll: '}'; lf.
	aBaselineClass methods , aBaselineClass class methods do: [ :each |
		| source |
		source := each sourceCode.
		aStream
			lf;
			nextPutAll: '{ #category : ' , each protocolName asString printString , ' }'; lf;
			nextPutAll: each methodClass name , ' >> ' , source lines first , ' ['; lf;
			nextPutAll: (source allButFirst: source lines first size); lf;
			nextPutAll: ']'; lf ]
]
