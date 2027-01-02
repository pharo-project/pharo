Class {
	#name : 'MCPackageLoaderTest',
	#superclass : 'MCTestCase',
	#instVars : [
		'loader'
	],
	#category : 'Monticello-Tests-Base',
	#package : 'Monticello-Tests',
	#tag : 'Base'
}

{ #category : 'helpers' }
MCPackageLoaderTest >> assertClassMovedFrom: oldPackageName to: newPackageName loadingInOrder: packageNames [

	| class |
	class := self createClassInPackageNamed: oldPackageName.

	self loadPackagesNamed: packageNames afterChange: [ class package: newPackageName ] undoneBy: [ class package: oldPackageName ].

	self assert: (testingEnvironment at: self movedClassName ifAbsent: [ nil ]) identicalTo: class.
	self assert: class package name equals: newPackageName.
	self denyClassOfPackageNamed: oldPackageName.
	self assertCollection: class selectors hasSameElements: #( value value: ).
	self assertCollection: class class selectors hasSameElements: #( registry ).
	self assertCollection: class class instVarNames hasSameElements: #( registry ).
	self assert: class comment equals: 'A class that moves'
]

{ #category : 'helpers' }
MCPackageLoaderTest >> createClassInPackageNamed: aPackageName [

	| class |
	class := self class classInstaller make: [ :builder |
		         builder
			         name: self movedClassName;
			         slots: #( value );
			         classSlots: #( registry );
			         comment: 'A class that moves' stamp: '';
			         package: aPackageName ].
	class compile: 'value ^ value' classified: 'accessing'.
	class compile: 'value: anObject value := anObject' classified: 'accessing'.
	class class compile: 'registry ^ registry' classified: 'accessing'.
	^ class
]

{ #category : 'helpers' }
MCPackageLoaderTest >> denyClassOfPackageNamed: aPackageName [

	self packageOrganizer packageNamed: aPackageName ifPresent: [ :package | self assertEmpty: package definedClasses ]
]

{ #category : 'accessing' }
MCPackageLoaderTest >> firstPackageName [

	^ #MonticelloMockFirstPackage
]

{ #category : 'helpers' }
MCPackageLoaderTest >> loadPackagesNamed: packageNames afterChange: changeBlock undoneBy: undoBlock [
	"Take the snapshots of the packages once the code is changed, come back to the previous code, then load all those snapshots with one loader."

	| packages snapshots |
	packages := packageNames collect: [ :name |
		            self packageOrganizer ensurePackage: name.
		            MCPackage named: name ].
	changeBlock value.
	snapshots := packages collect: [ :package | package snapshot ].
	undoBlock value.

	packages with: snapshots do: [ :package :snapshot | loader updatePackage: package withSnapshot: snapshot ].
	loader load
]

{ #category : 'accessing' }
MCPackageLoaderTest >> movedClassName [

	^ #MCMockMovedClass
]

{ #category : 'accessing' }
MCPackageLoaderTest >> secondPackageName [

	^ #MonticelloMockSecondPackage
]

{ #category : 'running' }
MCPackageLoaderTest >> setUp [
	super setUp.
	loader := MCPackageLoader new.
]

{ #category : 'running' }
MCPackageLoaderTest >> tearDown [

	{
		self firstPackageName.
		self secondPackageName } do: [ :name | self packageOrganizer removePackage: name ].
	super tearDown
]

{ #category : 'tests' }
MCPackageLoaderTest >> testCanLoadSnapshotInAnotherEnvironment [

	| env package |
	env := SystemEnvironment new.
	env at: #MCSnapshotTest put: MCSnapshotTest. 
	loader installSnapshot: self mockSnapshot.
	loader targetEnvironment: env.
	
	loader load.
	
	package := self packageOrganizer packageNamed: MCSnapshotResource mockPackageName.
	
	self assert: (env classNames includesAll: package definedClassNames).
	self assert: ((env allMethods collect: #name) includesAll: (package methods collect: #name)).

]

{ #category : 'tests' }
MCPackageLoaderTest >> testLoadClassMovedToAPackageLoadedAfter [

	self assertClassMovedFrom: self firstPackageName to: self secondPackageName loadingInOrder: {
		self firstPackageName.
		self secondPackageName }
]

{ #category : 'tests' }
MCPackageLoaderTest >> testLoadClassMovedToAPackageLoadedBefore [

	self assertClassMovedFrom: self secondPackageName to: self firstPackageName loadingInOrder: {
		self firstPackageName.
		self secondPackageName }
]

{ #category : 'tests' }
MCPackageLoaderTest >> testLoadMethodMovedToAnExtensionAndBack [

	| class extensionProtocol |
	class := self createClassInPackageNamed: self firstPackageName.
	extensionProtocol := '*' , self secondPackageName.

	self
		loadPackagesNamed: {
			self secondPackageName.
			self firstPackageName }
		afterChange: [ class compile: 'value ^ value' classified: extensionProtocol ]
		undoneBy: [ class compile: 'value ^ value' classified: 'accessing' ].
	self assert: (class >> #value) protocol name equals: extensionProtocol.

	loader := MCPackageLoader new.
	self
		loadPackagesNamed: {
			self firstPackageName.
			self secondPackageName }
		afterChange: [ class compile: 'value ^ value' classified: 'accessing' ]
		undoneBy: [ class compile: 'value ^ value' classified: extensionProtocol ].
	self assert: (class >> #value) protocol name equals: 'accessing'
]

{ #category : 'tests' }
MCPackageLoaderTest >> testLoadMovedClassIgnoresModificationInItsOldPackage [
	"Iceberg removes a class from its old package and modifies it to have no class side, then adds it in its new package."

	| class oldDefinition newDefinition |
	class := self createClassInPackageNamed: self firstPackageName.
	oldDefinition := class asClassDefinition.
	newDefinition := oldDefinition copy
		                 packageName: self secondPackageName;
		                 yourself.

	loader
		addDefinition: newDefinition;
		removeDefinition: oldDefinition;
		modifyDefinition: oldDefinition to: (self withoutClassInstanceVariables: oldDefinition);
		load.

	self assert: (testingEnvironment at: self movedClassName ifAbsent: [ nil ]) identicalTo: class.
	self assert: class package name equals: self secondPackageName.
	self assertCollection: class class instVarNames hasSameElements: #( registry )
]

{ #category : 'tests' }
MCPackageLoaderTest >> testLoadMovedClassKeepsInstancesSubclassesAndExtensions [

	| class subclass instance |
	class := self createClassInPackageNamed: self firstPackageName.
	class compile: 'extension ^ 42' classified: '*' , self secondPackageName.
	subclass := self class classInstaller make: [ :builder |
		            builder
			            name: #MCMockMovedClassSubclass;
			            superclass: class;
			            package: self secondPackageName ].
	instance := subclass new
		            value: 7;
		            yourself.

	self
		loadPackagesNamed: {
			self firstPackageName.
			self secondPackageName }
		afterChange: [ class package: self secondPackageName ]
		undoneBy: [
			class package: self firstPackageName.
			class compile: 'extension ^ 42' classified: '*' , self secondPackageName ].

	self assert: subclass superclass identicalTo: class.
	self assert: (testingEnvironment at: #MCMockMovedClassSubclass ifAbsent: [ nil ]) identicalTo: subclass.
	self assert: instance class identicalTo: subclass.
	self assert: instance value equals: 7.
	self assert: instance extension equals: 42
]

{ #category : 'tests' }
MCPackageLoaderTest >> testLoadRemovesClassInNoLoadedPackage [

	self createClassInPackageNamed: self firstPackageName.

	self
		loadPackagesNamed: {
			self firstPackageName.
			self secondPackageName }
		afterChange: [ (testingEnvironment at: self movedClassName) removeFromSystem ]
		undoneBy: [ self createClassInPackageNamed: self firstPackageName ].

	self deny: (testingEnvironment hasClassNamed: self movedClassName)
]

{ #category : 'tests' }
MCPackageLoaderTest >> testLoadRemovesMethodInNoLoadedPackage [

	| class |
	class := self createClassInPackageNamed: self firstPackageName.

	self
		loadPackagesNamed: {
			self firstPackageName.
			self secondPackageName }
		afterChange: [ class removeSelector: #value ]
		undoneBy: [ class compile: 'value ^ value' classified: 'accessing' ].

	self deny: (class includesSelector: #value).
	self assert: (class includesSelector: #value:)
]

{ #category : 'tests' }
MCPackageLoaderTest >> testRemovalWinsOverModificationOfTheSameDefinition [
	"Iceberg removes a class and modifies it to have no class side in the same load."

	| definition |
	definition := (self createClassInPackageNamed: self firstPackageName) asClassDefinition.

	loader
		removeDefinition: definition;
		modifyDefinition: definition to: (self withoutClassInstanceVariables: definition);
		load.

	self deny: (testingEnvironment hasClassNamed: self movedClassName)
]

{ #category : 'tests' }
MCPackageLoaderTest >> testValidateWarnsOnlyAboutMissingClasses [

	| warnings |
	warnings := OrderedCollection new.
	loader
		addDefinition: (MCMethodDefinition
			 className: #Object
			 selector: #mcMockLoadable
			 category: 'mock'
			 timeStamp: ''
			 source: 'mcMockLoadable');
		addDefinition: (MCMethodDefinition
			 className: #MCMockMissingClass
			 selector: #mcMockUnloadable
			 category: 'mock'
			 timeStamp: ''
			 source: 'mcMockUnloadable').

	[ loader validate ]
		on: Warning
		do: [ :warning |
			warnings add: warning messageText.
			warning resume ].

	self assert: warnings size equals: 1.
	self assert: (warnings first includesSubstring: 'MCMockMissingClass>>#mcMockUnloadable').
	self deny: (warnings first includesSubstring: 'mcMockLoadable')
]

{ #category : 'helpers' }
MCPackageLoaderTest >> withoutClassInstanceVariables: aClassDefinition [

	^ aClassDefinition copy
		  variables: (aClassDefinition variables reject: [ :each | each isClassInstanceVariable ]);
		  yourself
]
