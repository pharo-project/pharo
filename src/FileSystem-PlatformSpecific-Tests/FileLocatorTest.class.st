"
SUnit test for FileLocator
"
Class {
	#name : 'FileLocatorTest',
	#superclass : 'TestCase',
	#instVars : [
		'locator'
	],
	#category : 'FileSystem-PlatformSpecific-Tests',
	#package : 'FileSystem-PlatformSpecific-Tests'
}

{ #category : 'tests - compatibility' }
FileLocatorTest >> testAsAbsolute [
	locator := FileLocator image.
	self assert: locator asAbsolute equals: locator
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testBasename [
	locator := FileLocator image / 'griffle'.
	self assert: locator basename equals: 'griffle'
]

{ #category : 'tests' }
FileLocatorTest >> testCPath [
	| ref |
	ref := FileLocator C / 'WINDOWS'.
	self assert: (ref fileSystem isKindOf: FileSystem).
	self assert: ref path equals: (Path / 'C:' / 'WINDOWS')
]

{ #category : 'tests - creation' }
FileLocatorTest >> testCanCreateLocatorFromStringWhenDeepChild [
	| path |
	path := (FileLocator home / 'foo' / 'bar' / 'bee' / 'see') fullName.

	locator := FileLocator fromString: path ifNone: [ nil ].

	self
		assert: locator origin
		equals: #home.
	self
		assert: locator fullName
		equals: path
]

{ #category : 'tests - creation' }
FileLocatorTest >> testCanCreateLocatorFromStringWhenDirectChild [
	| path |
	path := (FileLocator home / 'foo') fullName.

	locator := FileLocator fromString: path ifNone: [ nil ].

	self
		assert: locator origin
		equals: #home.
	self
		assert: locator fullName
		equals: path
]

{ #category : 'tests - creation' }
FileLocatorTest >> testCanCreateLocatorFromStringWhenSamePath [
	| path |
	path := FileLocator home fullName.

	locator := FileLocator fromString: path ifNone: [ nil ].

	self
		assert: locator
		equals: FileLocator home.
	self
		assert: locator fullName
		equals: path
]

{ #category : 'tests - creation' }
FileLocatorTest >> testCananonicalize [
	| fl canonicalized |

	fl := FileLocator home / 'foo' / 'bar'.
	self assert: fl path isRelative.
	self assert: fl path size equals: 2.

	canonicalized := fl canonicalize.
	self assert: canonicalized path isRelative.
	self assert: canonicalized path size equals: 2
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testCommaAddsExtension [

	locator := FileLocator image / 'griffle'.
	self assert: (locator , 'plonk') basename equals: 'griffle.plonk'
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testCommaAddsExtensionAgain [

	locator := FileLocator image / 'griffle.plonk'.
	self assert: (locator , 'nurp') basename equals: 'griffle.plonk.nurp'
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testContainsLocator [

	locator := FileLocator image.
	self assert: (locator contains: locator / 'griffle')
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testContainsPath [

	locator := FileLocator image.
	self assert: (locator contains: (locator resolve / 'griffle') path)
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testContainsReference [

	locator := FileLocator image.
	self assert: (locator contains: (locator resolve / 'griffle'))
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testEqual [
	| a b |
	a := FileLocator image.
	b := FileLocator image.
	self deny: a identicalTo: b.
	self assert: a equals: b
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testExtension [
	locator := FileLocator image, 'bak'.
	self assert: (locator basename endsWith: '.bak')
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testFileSystem [
	locator := FileLocator image.
	self assert: (locator fileSystem isKindOf: FileSystem)
]

{ #category : 'tests - creation' }
FileLocatorTest >> testFromPathReturnsBlockValueIfPathNotPartOfAnOrigin [
	| path |
	path := '/foo' asFileReference path.

	locator := FileLocator fromPath: path ifNone: [ nil ].

	self
		assert: locator
		equals: nil
]

{ #category : 'tests - creation' }
FileLocatorTest >> testGetRightLocatorWhenCreatingFromString [
	| path |
	path := (FileLocator documents / 'foo') fullName.

	locator := FileLocator fromString: path ifNone: [ nil ].

	self
		assert: locator origin
		equals: #documents.
	self
		assert: locator fullName
		equals: path
]

{ #category : 'tests' }
FileLocatorTest >> testIfAbsent [
	| reference |
	reference := FileLocator temp / (FileReference newTempFilePrefix: 'plonk-' suffix: '') basename.
	reference ensureCreateFile.
	[ reference ifAbsent: [ :file | self fail ].
	reference delete.
	self assert: (reference ifAbsent: [ 'plonk' ]) equals: 'plonk' ]
		ensure: [ reference ensureDelete ]
]

{ #category : 'tests' }
FileLocatorTest >> testIfExists [
	| reference |
	reference := FileLocator temp / (FileReference newTempFilePrefix: 'plonk-' suffix: '') basename.
	reference ensureCreateFile.
	[ self assert: (reference ifExists: [ :file | file basename ]) equals: reference basename.
	reference delete.
	reference ifExists: [ :file | self fail ] ]
		ensure: [ reference ensureDelete ]
]

{ #category : 'tests' }
FileLocatorTest >> testIfExistsIfAbsent [
	| reference |
	reference := FileLocator temp / (FileReference newTempFilePrefix: 'plonk-' suffix: '') basename.
	reference ensureCreateFile.
	[ self assert: (reference ifExists: [ true ] ifAbsent: [ false ]).
	reference delete.
	self assert: (reference ifExists: [ false ] ifAbsent: [ true ]) ]
		ensure: [ reference ensureDelete ]
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testImageDirectory [
	locator := FileLocator image.
	self assert: locator resolve equals: FileLocator image resolve
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testIsAbsolute [
	locator := FileLocator image.
	self assert: locator isAbsolute
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testIsHidden [

	locator := FileLocator image.
	self deny: locator isHidden
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testIsNotRoot [
	locator := FileLocator image.
	self deny: locator isRoot
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testIsRelative [
	locator := FileLocator image.
	self deny: locator isRelative
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testIsRoot [
	locator := FileLocator image.
	(locator resolve path size) timesRepeat: [ locator := locator / '..' ].
	self assert: locator resolve canonicalize isRoot
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testLocalDirectory [
	locator := FileLocator localDirectory.
	self assert: locator resolve fullName equals: (FileLocator imageDirectory resolve / (SystemResolver defaultLocalDirectoryName)) fullName
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testMoveTo [
	| suffix old new |
	suffix := UUID new asString36.
	[
		old := FileLocator imageDirectory / ('testMoveTo_old-' , suffix).
		old ensureCreateFile.

		new := FileLocator home / ('testMoveTo_new-' , suffix).
		old moveTo: new.

		self deny: old exists.
		self assert: new exists.
	] ensure: [
		old ifNotNil: [ old ensureDelete ].
		new ifNotNil: [ new ensureDelete ].
	]
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testOriginBasename [
	locator := FileLocator image.
	self assert: locator basename equals: FileLocator image resolve basename
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testParent [
	locator := FileLocator image.
	self assert: locator parent resolve equals: FileLocator imageDirectory resolve
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testRenameToDoesNotChangeTheLocator [

	| suffix renamed |
	suffix := UUID new asString36.
	locator := FileLocator imageDirectory / ('testRenameTo_old-' , suffix).
	[
		locator ensureCreateFile.
		renamed := locator renameTo: 'testRenameTo_new-' , suffix.

		self assert: locator basename equals: 'testRenameTo_old-' , suffix.
		self deny: locator exists.
		self assert: renamed basename equals: 'testRenameTo_new-' , suffix.
		self assert: renamed exists ] ensure: [
		locator ensureDelete.
		(FileLocator imageDirectory / ('testRenameTo_new-' , suffix)) ensureDelete ]
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testRenameToOfACopyDoesNotChangeTheOriginal [

	| suffix copy |
	suffix := UUID new asString36.
	locator := FileLocator imageDirectory / ('testRenameTo_old-' , suffix).
	[
		locator ensureCreateFile.
		copy := locator copy.
		copy renameTo: 'testRenameTo_new-' , suffix.

		self assert: locator basename equals: 'testRenameTo_old-' , suffix ] ensure: [
		locator ensureDelete.
		(FileLocator imageDirectory / ('testRenameTo_new-' , suffix)) ensureDelete ]
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testResolveAbsoluteReference [
	| result reference |
	locator := FileLocator image / 'plonk'.
	reference := FileSystem memory / 'griffle'.
	result := locator resolve: reference.
	self assert: result identicalTo: reference
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testResolveCompoundString [
	| result compound |
	locator := FileLocator image / 'plonk'.
	compound := 'griffle', locator fileSystem delimiter asString, 'nurp'.
	result := locator resolve: compound.
	self assert: result class equals: locator class.
	self assert: result origin equals: locator origin.
	self assert: result path equals: ((Path * 'plonk') / 'griffle' / 'nurp')
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testResolveEmptyString [
	locator := FileLocator image / 'plonk'.
	self assert: (locator resolve: '') equals: locator
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testResolvePath [
	| result path |
	locator := FileLocator image / 'plonk'.
	result := locator resolve: (Path * 'griffle').
	path := (Path * 'plonk') / 'griffle'.
	self assert: result class equals: locator class.
	self assert: result origin equals: locator origin.
	self assert: result path equals: path
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testResolveRelativeReference [
	| result reference |
	locator := FileLocator image / 'plonk'.
	self flag: 'this is a bit weird...'.
	reference := FileSystem memory * 'griffle'.
	result := locator resolve: reference.
	self assert: result class equals: locator class.
	self assert: result origin equals: locator origin.
	self assert: result path equals: reference path
]

{ #category : 'tests - resolution' }
FileLocatorTest >> testResolveString [
	| result path |
	locator := FileLocator image / 'plonk'.
	result := locator resolve: 'griffle'.
	path := (Path * 'plonk') / 'griffle'.
	self assert: result class equals: locator class.
	self assert: result origin equals: locator origin.
	self assert: result path equals: path
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testSlash [
	locator := FileLocator image / 'griffle'.
	self assert: locator equals: (FileLocator image / 'griffle')
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testSlashEmptyString [
	locator := FileLocator image / 'griffle'.
	self assert: locator / '' equals: locator
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testWithExtensionAddsExtension [
	locator := FileLocator image / 'griffle'.
	self assert: (locator withExtension: 'plonk') basename equals: 'griffle.plonk'
]

{ #category : 'tests - compatibility' }
FileLocatorTest >> testWithExtensionReplacesExtension [
	locator := FileLocator image / 'griffle.nurp'.
	self assert: (locator withExtension: 'plonk') basename equals: 'griffle.plonk'
]
