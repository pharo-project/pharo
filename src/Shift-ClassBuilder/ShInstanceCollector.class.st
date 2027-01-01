"
I find the instances to migrate in the commit of a class modification, for all its instance migrations (`ShInstanceMigration`) at once, and the copy that replaces each one.

## Design Rationale

- `#collectInstances` and `#newVersionsOf:` run right before the become. They create only arrays and the copies: the class that the modification replaces can be a collection or a stream, and an instance that I would create after I collected them would not be replaced. This is why I do not use `select:` or `collect:`. See `ShClassModification>>#replaceOldObjects`.
- The identity hash of a class is its index in the class table of the virtual machine: I find the migration of an object in an array, without a dictionary.

## Variables

### Instance variables

- **migrations** (`Collection` of `ShInstanceMigration`): the migrations whose instances I collect.
- **migrationsByClassHash** (`Array`): each migration, at the identity hash of its old class plus one.
"
Class {
	#name : 'ShInstanceCollector',
	#superclass : 'Object',
	#instVars : [
		'migrations',
		'migrationsByClassHash'
	],
	#category : 'Shift-ClassBuilder-Installer',
	#package : 'Shift-ClassBuilder',
	#tag : 'Installer'
}

{ #category : 'instance creation' }
ShInstanceCollector class >> on: aCollectionOfMigrations [

	^ self new
		  migrations: aCollectionOfMigrations;
		  yourself
]

{ #category : 'private' }
ShInstanceCollector >> classOf: anObject [
	"As Object>>#class, without a message to anObject, which can be a proxy"

	<primitive: 111>
	^ self primitiveFailed
]

{ #category : 'collecting' }
ShInstanceCollector >> collectInstances [
	"Answer the instances of the old classes of the migrations. A scan of the heap per class is faster for a few classes, one scan of all the objects for more"

	| instances |
	migrations size > self maximumClassesScannedOneByOne ifTrue: [ ^ self collectInstancesAmongAllObjects ].
	instances := #(  ).
	migrations do: [ :migration | instances := instances , migration oldClass allInstances ].
	^ instances
]

{ #category : 'private' }
ShInstanceCollector >> collectInstancesAmongAllObjects [
	"The array of all the objects is new: the instances found go to its beginning"

	| objects count |
	objects := SystemNavigation default allObjects.
	count := 0.
	1 to: objects size do: [ :index |
		| object hash |
		object := objects at: index.
		hash := (self classOf: object) basicIdentityHash.
		(hash < migrationsByClassHash size and: [ (migrationsByClassHash at: hash + 1) isNotNil and: [ (self migrationOf: object) isNotNil ] ]) ifTrue: [
			count := count + 1.
			objects at: count put: object ] ].
	^ objects copyFrom: 1 to: count
]

{ #category : 'private' }
ShInstanceCollector >> maximumClassesScannedOneByOne [
	"A scan of the heap for the instances of one class takes about a tenth of a scan of all the objects"

	^ 8
]

{ #category : 'accessing' }
ShInstanceCollector >> migrationOf: anObject [
	"Answer the migration of the instances of the class of anObject, nil if they do not migrate"

	| class hash migration |
	class := self classOf: anObject.
	hash := class basicIdentityHash.
	hash < migrationsByClassHash size ifFalse: [ ^ nil ].
	migration := migrationsByClassHash at: hash + 1.
	(migration isNil or: [ migration oldClass ~~ class ]) ifTrue: [ ^ nil ].
	^ migration
]

{ #category : 'accessing' }
ShInstanceCollector >> migrations: aCollection [
	"The identity hash of a class is its index in the class table of the virtual machine: an array gives the migration of an object without a dictionary"

	migrations := aCollection.
	migrationsByClassHash := Array new: (migrations inject: 0 into: [ :maximum :migration | maximum max: migration oldClass basicIdentityHash ]) + 1.
	migrations do: [ :migration | migrationsByClassHash at: migration oldClass basicIdentityHash + 1 put: migration ]
]

{ #category : 'collecting' }
ShInstanceCollector >> newVersionsOf: instances [
	"Answer the copy of each instance for its new class, or nil when an instance has none: the code of the slots created it while it ran"

	| newVersions |
	newVersions := Array new: instances size.
	1 to: instances size do: [ :index |
		| instance newVersion |
		instance := instances at: index.
		newVersion := (self migrationOf: instance) newVersionOf: instance.
		newVersion ifNil: [ ^ nil ].
		newVersions at: index put: newVersion ].
	^ newVersions
]
